#define WIN32_LEAN_AND_MEAN
#define NOMINMAX
#include <windows.h>
#include <cstdio>
#include <string>
#include "crt.hxx"

static HANDLE input, output;
static Screen screen{};
static int cursor=-1;
static const uint32_t *pixels;
static CRT *crt;
static constexpr wchar_t privateTitle[]=L"Local\\KayproScreen-";
static constexpr DWORD reportSize=24*81+1;

static int error(const wchar_t *action) {
    DWORD code=GetLastError();
    wchar_t msg[512];
    swprintf_s(msg,L"%s (Windows error %lu)",action,code);
    MessageBoxW(nullptr,msg,L"Kaypro II",MB_ICONERROR);
    return 1;
}

static bool refresh() {
    CONSOLE_SCREEN_BUFFER_INFO info;
    CONSOLE_CURSOR_INFO caret;
    CHAR_INFO chars[80*24];
    if (!GetConsoleScreenBufferInfo(output,&info) || !GetConsoleCursorInfo(output,&caret))
        return false;
    SHORT top=std::max<SHORT>(0,info.dwCursorPosition.Y-23);
    SMALL_RECT rect={0,top,79,SHORT(top+23)};
    if (!ReadConsoleOutputW(output,chars,{80,24},{0,0},&rect) ||
        rect.Right!=79 || rect.Bottom!=top+23) return false;
    int pos=caret.bVisible && GetTickCount64()%1000<550 ?
        (info.dwCursorPosition.Y-top)*80+info.dwCursorPosition.X : -1;
    bool changed=!pixels || pos!=cursor;
    cursor=pos;
    for (int i=0; i<80*24; ++i) {
        WORD attr=chars[i].Attributes;
        bool reverse=((attr&0xf0)>(attr&15)*16) != bool(attr&COMMON_LVB_REVERSE_VIDEO);
        Cell cell={char16_t(chars[i].Char.UnicodeChar),reverse,bool(attr&COMMON_LVB_UNDERSCORE)};
        auto& prev=screen[i];
        if (prev.ch!=cell.ch || prev.inverse!=cell.inverse || prev.underline!=cell.underline)
            changed=true;
        prev=cell;
    }
    if (changed) pixels=crt->render(screen,cursor);
    return changed;
}

static void key(UINT vk, LPARAM flags, wchar_t ch, bool down) {
    DWORD mods=0;
    if (GetKeyState(VK_SHIFT)<0) mods|=SHIFT_PRESSED;
    if (GetKeyState(VK_CONTROL)<0) mods|=LEFT_CTRL_PRESSED;
    if (GetKeyState(VK_MENU)<0) mods|=LEFT_ALT_PRESSED;
    if (GetKeyState(VK_CAPITAL)&1) mods|=CAPSLOCK_ON;
    if (flags & (1<<24)) mods|=ENHANCED_KEY;
    INPUT_RECORD rec{};
    rec.EventType=KEY_EVENT;
    auto& k=rec.Event.KeyEvent;
    k.bKeyDown=down;
    k.wRepeatCount=LOWORD(flags);
    k.wVirtualKeyCode=WORD(vk);
    k.wVirtualScanCode=WORD((flags>>16)&255);
    k.uChar.UnicodeChar=ch;
    k.dwControlKeyState=mods;
    DWORD written;
    WriteConsoleInputW(input,&rec,1,&written);
}

static void toggleFullscreen(HWND hwnd) {
    static WINDOWPLACEMENT saved{sizeof(WINDOWPLACEMENT)};
    LONG_PTR style=GetWindowLongPtrW(hwnd,GWL_STYLE);
    constexpr UINT flags=SWP_FRAMECHANGED|SWP_NOOWNERZORDER;
    if (style & WS_OVERLAPPEDWINDOW) {
        MONITORINFO monitor{sizeof(MONITORINFO)};
        if (!GetWindowPlacement(hwnd,&saved) ||
            !GetMonitorInfoW(MonitorFromWindow(hwnd,MONITOR_DEFAULTTONEAREST),&monitor)) return;
        const RECT& r=monitor.rcMonitor;
        SetWindowLongPtrW(hwnd,GWL_STYLE,style & ~LONG_PTR(WS_OVERLAPPEDWINDOW));
        SetWindowPos(hwnd,HWND_TOP,r.left,r.top,r.right-r.left,r.bottom-r.top,flags);
    } else {
        SetWindowLongPtrW(hwnd,GWL_STYLE,style | WS_OVERLAPPEDWINDOW);
        SetWindowPlacement(hwnd,&saved);
        SetWindowPos(hwnd,nullptr,0,0,0,0,flags|SWP_NOMOVE|SWP_NOSIZE|SWP_NOZORDER);
    }
}

static LRESULT CALLBACK windowProc(HWND hwnd, UINT msg, WPARAM wp, LPARAM lp) {
    switch (msg) {
        case WM_KEYDOWN:
            if (wp==VK_F11) {
                if (!(lp & (1<<30))) toggleFullscreen(hwnd); // Ignore auto-repeat.
                return 0;
            }
            if ((wp>=VK_PRIOR && wp<=VK_DOWN) || wp==VK_INSERT || wp==VK_DELETE ||
                (wp>=VK_F1 && wp<=VK_F12))
                key(UINT(wp),lp,0,true);
            return 0;
        case WM_CHAR:
            key(MapVirtualKeyW((lp>>16)&255,MAPVK_VSC_TO_VK),lp,wchar_t(wp),true);
            return 0;
        case WM_KEYUP:
            if (wp==VK_F11) return 0;
            key(UINT(wp),lp,0,false);
            return 0;
        case WM_ERASEBKGND: return 1;
        case WM_PAINT: {
            PAINTSTRUCT paint;
            HDC dc=BeginPaint(hwnd,&paint);
            RECT rc;
            GetClientRect(hwnd,&rc);
            int w=std::min(rc.right,rc.bottom*4/3), h=w*3/4;
            int x=(rc.right-w)/2,y=(rc.bottom-h)/2;
            if (pixels && w>0 && h>0) {
                BITMAPINFO bmi{};
                bmi.bmiHeader={sizeof(BITMAPINFOHEADER),CRT::width,-CRT::height,1,32,BI_RGB};
                SetStretchBltMode(dc,HALFTONE);
                SetBrushOrgEx(dc,0,0,nullptr);
                StretchDIBits(dc,x,y,w,h,0,0,CRT::width,CRT::height,pixels,&bmi,DIB_RGB_COLORS,SRCCOPY);
                ExcludeClipRect(dc,x,y,x+w,y+h);
            }
            FillRect(dc,&rc,(HBRUSH)GetStockObject(BLACK_BRUSH));
            EndPaint(hwnd,&paint);
            return 0;
        }
        case WM_DESTROY: PostQuitMessage(0); return 0;
    }
    return DefWindowProcW(hwnd,msg,wp,lp);
}

static bool start(const std::wstring& path, std::wstring cmd, PROCESS_INFORMATION& pi,
                  wchar_t *title=nullptr) {
    STARTUPINFOW si{};
    si.cb=sizeof(si);
    if (title) {
        si.lpTitle=title;
        si.dwFlags=STARTF_USECOUNTCHARS;
        si.dwXCountChars=80;
        si.dwYCountChars=24;
    }
    if (!CreateProcessW(path.c_str(),cmd.data(),nullptr,nullptr,FALSE,
                        title ? CREATE_NO_WINDOW : 0,nullptr,nullptr,&si,&pi)) return false;
    CloseHandle(pi.hThread);
    return true;
}

static int waitFor(PROCESS_INFORMATION& pi) {
    WaitForSingleObject(pi.hProcess,INFINITE);
    DWORD result=1;
    GetExitCodeProcess(pi.hProcess,&result);
    CloseHandle(pi.hProcess);
    return int(result);
}

// The private console disappears on exit. Preserve diagnostics, -p reports
// and short-lived programs' final text for an interactive caller.
static void saveFinalText(const wchar_t *name) {
    std::wstring text;
    for (SHORT row=0; row<24; ++row) {
        wchar_t line[80];
        DWORD count=0;
        if (!ReadConsoleOutputCharacterW(output,line,80,{0,row},&count)) break;
        while (count && line[count-1]==L' ') --count;
        text.append(line,count);
        text+=L"\n";
    }
    size_t end=text.find_last_not_of(L"\r\n");
    if (end==std::wstring::npos) return;
    text.resize(end+1);
    text+=L"\n";
    HANDLE mapping=OpenFileMappingW(FILE_MAP_WRITE,FALSE,name);
    if (!mapping) return;
    auto dest=static_cast<wchar_t*>(MapViewOfFile(mapping,FILE_MAP_WRITE,0,0,0));
    if (dest) {
        wcscpy_s(dest,reportSize,text.c_str());
        UnmapViewOfFile(dest);
    }
    CloseHandle(mapping);
}

static int run(const std::wstring& emulator,const std::wstring& command, bool performance, const wchar_t *name) {
    SetProcessDPIAware();
    input=GetStdHandle(STD_INPUT_HANDLE);
    output=GetStdHandle(STD_OUTPUT_HANDLE);
    CONSOLE_SCREEN_BUFFER_INFOEX info{};
    info.cbSize=sizeof(info);
    if (!GetConsoleScreenBufferInfoEx(output,&info)) return error(L"Cannot open private console");
    info.dwSize=info.dwMaximumWindowSize={80,24};
    info.srWindow={0,0,80,24};
    info.wAttributes=7;
    SetConsoleScreenBufferInfoEx(output,&info);
    SMALL_RECT full={0,0,79,23};
    SetConsoleWindowInfo(output,TRUE,&full);
    SetConsoleScreenBufferSize(output,{80,24});
    if (!GetConsoleScreenBufferInfoEx(output,&info) || info.dwSize.X!=80 || info.dwSize.Y!=24)
        return error(L"Cannot set private console to 80 x 24");
    SetConsoleOutputCP(437);
    SetConsoleCP(437);
    SetConsoleMode(output,ENABLE_PROCESSED_OUTPUT|ENABLE_WRAP_AT_EOL_OUTPUT|
                          ENABLE_VIRTUAL_TERMINAL_PROCESSING);
    HINSTANCE instance=GetModuleHandleW(nullptr);
    auto resource=FindResourceW(instance,MAKEINTRESOURCEW(101),RT_RCDATA);
    auto font=static_cast<const uint8_t*>(LockResource(LoadResource(instance,resource)));
    if (!font || SizeofResource(instance,resource)!=2048) return error(L"Missing character ROM");
    CRT display(font);
    crt=&display;
    WNDCLASSW wc{};
    wc.hInstance=instance;
    wc.lpfnWndProc=windowProc;
    wc.lpszClassName=L"KayproCRT";
    wc.hCursor=LoadCursorW(nullptr,IDC_ARROW);
    wc.style=CS_HREDRAW|CS_VREDRAW;
    if (!RegisterClassW(&wc)) return error(L"Cannot register window");
    RECT area{};
    SystemParametersInfoW(SPI_GETWORKAREA,0,&area,0);
    int scale=std::min({320L,(area.right-area.left)*9/40,(area.bottom-area.top)*9/30});
    RECT rect={0,0,4*scale,3*scale};
    AdjustWindowRect(&rect,WS_OVERLAPPEDWINDOW,FALSE);
    HWND hwnd=CreateWindowW(wc.lpszClassName,L"Kaypro II",WS_OVERLAPPEDWINDOW,
        CW_USEDEFAULT,CW_USEDEFAULT,rect.right-rect.left,rect.bottom-rect.top,
        nullptr,nullptr,instance,nullptr);
    if (!hwnd) return error(L"Cannot create CRT window");
    PROCESS_INFORMATION child{};
    if (!start(emulator,command,child)) return error(L"Cannot launch ntvcm.exe");
    ULONGLONG started=GetTickCount64();
    ShowWindow(hwnd,SW_SHOW);
    bool done=false;
    while (!done) {
        if (WaitForSingleObject(child.hProcess,0)==WAIT_OBJECT_0) break;
        if (refresh()) InvalidateRect(hwnd,nullptr,FALSE);
        MsgWaitForMultipleObjects(1,&child.hProcess,FALSE,25,QS_ALLINPUT);
        MSG msg;
        while (PeekMessageW(&msg,nullptr,0,0,PM_REMOVE)) {
            if (msg.message==WM_QUIT) { done=true; break; }
            TranslateMessage(&msg);
            DispatchMessageW(&msg);
        }
    }
    if (done) TerminateProcess(child.hProcess,1);
    int result=waitFor(child);
    if (!done && (performance || result || GetTickCount64()-started<500)) saveFinalText(name);
    return result;
}

int wmain(int argc,wchar_t **argv) {
    wchar_t filename[32768];
    if (!GetModuleFileNameW(nullptr,filename,32768)) return error(L"Cannot locate kaypro.exe");
    std::wstring dir(filename);
    dir.resize(dir.find_last_of(L'\\')+1);
    std::wstring emulator=dir+L"ntvcm.exe";
    if (GetFileAttributesW(emulator.c_str())==INVALID_FILE_ATTRIBUTES)
        emulator=dir+L"..\\ntvcm.exe";

    // Keep the original tail, including empty arguments and embedded quotes.
    const wchar_t *tail=GetCommandLineW();
    bool quoted=false;
    while (*tail && (quoted || (*tail!=L' ' && *tail!=L'\t'))) {
        if (*tail==L'"') quoted=!quoted;
        ++tail;
    }
    std::wstring command=L"\""+emulator+L"\""+tail;
    STARTUPINFOW si{};
    GetStartupInfoW(&si);
    if (si.lpTitle && !wcsncmp(si.lpTitle,privateTitle,wcslen(privateTitle))) {
        bool performance=false;
        for (int i=1; i<argc && (argv[i][0]=='-' || argv[i][0]=='/'); ++i)
            if (!wcscmp(argv[i]+1,L"p")) performance=true;
        return run(emulator,command,performance,si.lpTitle);
    }

    // A console-subsystem process started with CREATE_NO_WINDOW gets a real,
    // invisible console. Its child shares that console, never the caller's.
    bool help=argc==1 || ((argv[1][0]=='-' || argv[1][0]=='/') &&
              (!wcscmp(argv[1]+1,L"?") || !wcscmp(argv[1]+1,L"V")));
    PROCESS_INFORMATION pi{};
    if (help) {
        if (!start(emulator,command,pi)) return error(L"Cannot launch ntvcm.exe");
        return waitFor(pi);
    }
    // Use the private console title to identify the return buffer without
    // consuming any command-line arguments or inheriting standard handles.
    std::wstring name=privateTitle+std::to_wstring(GetCurrentProcessId());
    HANDLE mapping=CreateFileMappingW(INVALID_HANDLE_VALUE,nullptr,PAGE_READWRITE,0,
                                      reportSize*sizeof(wchar_t),name.c_str());
    if (!mapping || GetLastError()==ERROR_ALREADY_EXISTS) return error(L"Cannot create output buffer");
    if (!start(filename,GetCommandLineW(),pi,name.data())) return error(L"Cannot start Kaypro II");
    int result=waitFor(pi);
    auto text=static_cast<const wchar_t*>(MapViewOfFile(mapping,FILE_MAP_READ,0,0,0));
    if (text) {
        wprintf(L"%.*ls",int(reportSize),text);
        UnmapViewOfFile(text);
    }
    CloseHandle(mapping);
    return result;
}
