// One SDL window and one embedded CP/M machine, driven by the CPU loop.
#define SDL_MAIN_HANDLED
#include <SDL.h>
#include <vterm.h>
#include <cstdarg>
#include <cstring>
#include <cstdio>
#include <memory>
#include <string>
#include "host.hxx"
#include "keyboard.hxx"
#include "font.inc"
#ifdef KAYPRO_SMOKE
#include "smoke.hxx"
#endif

namespace kaypro {
static constexpr char title[]="Kaypro II";

// Handle printable text with the host keyboard layout, including dead keys.
// Special keys and Ctrl combinations have no SDL_TEXTINPUT event.
static std::string keyboard(const SDL_Event& e) {
    if (e.type==SDL_TEXTINPUT) return e.text.text;
    if (e.type!=SDL_KEYDOWN) return {};
    auto sym=e.key.keysym.sym;
    if (e.key.keysym.mod & KMOD_CTRL) {
        if (sym>='a' && sym<='z') return std::string(1,char(sym-'a'+1));
        if (sym>='[' && sym<='_') return std::string(1,char(sym-64));
        if (sym==' ') return std::string(1,0);
    }
    switch (sym) {
        case SDLK_KP_ENTER: case SDLK_RETURN: return "\r";
        case SDLK_BACKSPACE: return "\b";
        case SDLK_ESCAPE: return "\x1b";
        case SDLK_TAB: return "\t";
        case SDLK_UP: return "\x05";
        case SDLK_DOWN: return "\x18";
        case SDLK_RIGHT: return "\x04";
        case SDLK_LEFT: return "\x13";
        case SDLK_PAGEUP: return "\x12";
        case SDLK_PAGEDOWN: return "\x03";
        case SDLK_DELETE: return "\x7f";
    }
    return {};
}

struct Terminal {
    static constexpr int rows=24;
    bool visible=true, dirty=true;
    VTerm *vt;
    VTermScreen *screen;
    VTermScreenCallbacks callbacks{};
    std::string pending;

    Terminal() : vt(vterm_new(rows,80)) {
        vterm_set_utf8(vt,1);
        screen=vterm_obtain_screen(vt);
        callbacks.settermprop=[](VTermProp prop,VTermValue *value,void *ctx) {
            if (prop==VTERM_PROP_CURSORVISIBLE)
                static_cast<Terminal*>(ctx)->visible=value->boolean;
            return 1;
        };
        vterm_screen_set_callbacks(screen,&callbacks,this);
        vterm_screen_enable_altscreen(screen,1);
        vterm_screen_reset(screen,1);
    }

    ~Terminal() { vterm_free(vt); }

    void feed(const char *data,size_t len) {
        vterm_input_write(vt,data,len);
        dirty=true;
    }

    int cursor() const {
        if (!visible || SDL_GetTicks()%540>=270) return -1;
        VTermPos pos{};
        vterm_state_get_cursorpos(vterm_obtain_state(vt),&pos);
        return pos.row*80+pos.col;
    }

    void report() const {
        std::string text(80*rows*6,' ');
        text.resize(vterm_screen_get_text(screen,text.data(),text.size(),{0,rows,0,80}));
        auto last=text.find_last_not_of(" \r\n");
        if (last!=std::string::npos) {
            text.resize(last+1);
            puts(text.c_str());
        }
    }
};

struct Host {
    Terminal term;
    KayproKeyboard panel;
    CRT crt{font};
    Screen cells{};
    SDL_Rect area{0,0,1024,768};
    SDL_Window *window=nullptr;
    SDL_Renderer *renderer=nullptr;
    SDL_Texture *texture=nullptr,*keys=nullptr;
    int savedWidth=0,savedHeight=0,lastCursor=-2;
    bool running=true,paint=true;
    Uint32 lastPoll=0,started=0;

    ~Host() {
        SDL_DestroyTexture(keys);
        SDL_DestroyTexture(texture);
        SDL_DestroyRenderer(renderer);
        SDL_DestroyWindow(window);
        SDL_Quit();
    }

    bool init() {
        SDL_SetMainReady();
        if (SDL_Init(SDL_INIT_VIDEO|SDL_INIT_TIMER)) return false;
        SDL_GetDisplayUsableBounds(0,&area);
        int w=panel.fitWidth(area.w,area.h);
        window=SDL_CreateWindow(title,SDL_WINDOWPOS_CENTERED,SDL_WINDOWPOS_CENTERED,
            w,w*panel.viewHeight()/CRT::width,SDL_WINDOW_RESIZABLE|SDL_WINDOW_ALLOW_HIGHDPI);
        SDL_SetHint(SDL_HINT_RENDER_SCALE_QUALITY,"linear");
        renderer=window ? SDL_CreateRenderer(window,-1,0) : nullptr;
        texture=renderer ? SDL_CreateTexture(renderer,SDL_PIXELFORMAT_RGB888,
            SDL_TEXTUREACCESS_STREAMING,CRT::width,CRT::height) : nullptr;
        keys=texture ? SDL_CreateTexture(renderer,SDL_PIXELFORMAT_RGB888,
            SDL_TEXTUREACCESS_STREAMING,CRT::width,KayproKeyboard::height) : nullptr;
        if (!keys || SDL_RenderSetLogicalSize(renderer,CRT::width,panel.viewHeight())) return false;
        SDL_StartTextInput();
        started=SDL_GetTicks();
        return true;
    }

    bool update() {
        if (!running) return false;
        Uint32 now=SDL_GetTicks();
        if (now-lastPoll<8) return true;
        lastPoll=now;
        SDL_Event e;
#ifdef KAYPRO_SMOKE
        while (smokePoll(window,&e)) {
#else
        while (SDL_PollEvent(&e)) {
#endif
            if (e.type==SDL_QUIT) return running=false;
            if (e.type==SDL_WINDOWEVENT) {
                if (e.window.event==SDL_WINDOWEVENT_FOCUS_LOST) panel.reset();
                paint=true;
            }
            if (e.type==SDL_MOUSEBUTTONDOWN && e.button.button==SDL_BUTTON_LEFT) {
                // SDL maps mouse coordinates through the logical viewport.
                int c=panel.press(e.button.x,e.button.y);
                if (c>=0) term.pending+=char(c);
                paint=true;
            }
            if (e.type==SDL_MOUSEBUTTONUP && e.button.button==SDL_BUTTON_LEFT) {
                panel.release();
                paint=true;
            }
            if (e.type==SDL_KEYDOWN && e.key.keysym.sym==SDLK_F10 && !e.key.repeat) {
                panel.toggle();
                SDL_RenderSetLogicalSize(renderer,CRT::width,panel.viewHeight());
                if (!(SDL_GetWindowFlags(window)&(SDL_WINDOW_FULLSCREEN|SDL_WINDOW_MAXIMIZED))) {
                    SDL_GetDisplayUsableBounds(SDL_GetWindowDisplayIndex(window),&area);
                    int w=panel.fitWidth(area.w,area.h);
                    SDL_SetWindowSize(window,w,w*panel.viewHeight()/CRT::width);
                }
                paint=true;
            }
            if ((e.type==SDL_KEYDOWN || e.type==SDL_KEYUP) && e.key.keysym.sym==SDLK_F11) {
                if (e.type==SDL_KEYDOWN && !e.key.repeat) {
                    bool full=SDL_GetWindowFlags(window)&SDL_WINDOW_FULLSCREEN;
                    if (!full) SDL_GetWindowSize(window,&savedWidth,&savedHeight);
                    if (SDL_SetWindowFullscreen(window,full ? 0 : SDL_WINDOW_FULLSCREEN_DESKTOP))
                        fprintf(stderr,"Fullscreen: %s\n",SDL_GetError());
                    else if (full && savedWidth && !(SDL_GetWindowFlags(window)&SDL_WINDOW_MAXIMIZED))
                        // Bare X11 servers may leave the window at desktop size.
                        SDL_SetWindowSize(window,savedWidth,savedHeight);
                    paint=true;
                }
            } else term.pending+=keyboard(e);
        }
        int cursor=term.cursor();
        if (term.dirty || cursor!=lastCursor) {
            if (term.dirty) {
                vterm_screen_flush_damage(term.screen);
                for (int i=0;i<term.rows*80;++i) {
                    VTermScreenCell cell{};
                    vterm_screen_get_cell(term.screen,{i/80,i%80},&cell);
                    cells[i]={char16_t(cell.chars[0] ? cell.chars[0] : ' '),
                              bool(cell.attrs.reverse),bool(cell.attrs.underline)};
                }
                term.dirty=false;
            }
            SDL_UpdateTexture(texture,nullptr,crt.render(cells,cursor),CRT::width*4);
            lastCursor=cursor;
            paint=true;
        }
        if (paint) {
            SDL_RenderClear(renderer);
            SDL_Rect display{0,0,CRT::width,CRT::height};
            SDL_RenderCopy(renderer,texture,nullptr,&display);
            if (panel.visible) {
                SDL_Rect deck{0,CRT::height,CRT::width,KayproKeyboard::height};
                SDL_UpdateTexture(keys,nullptr,panel.render(font),CRT::width*4);
                SDL_RenderCopy(renderer,keys,nullptr,&deck);
            }
            SDL_RenderPresent(renderer);
            paint=false;
        }
        return true;
    }
};

static std::unique_ptr<Host> host;

bool open() {
    host=std::make_unique<Host>();
    if (host->init()) return true;
    fprintf(stderr,"%s: %s\n",title,SDL_GetError());
    host.reset();
    return false;
}

bool pump() { return host->update(); }
bool ready() { return !host->term.pending.empty(); }

int read() {
    while (!ready()) {
        if (!pump()) return EOF;
        if (!ready()) SDL_Delay(2);
    }
    auto& pending=host->term.pending;
    unsigned char c=pending.front();
    pending.erase(0,1);
    return c;
}

void wait(unsigned ms) {
    Uint32 start=SDL_GetTicks();
    while (pump()) {
        Uint32 elapsed=SDL_GetTicks()-start;
        if (elapsed>=ms) break;
        SDL_Delay(std::min(8u,ms-elapsed));
    }
}

// Pump events during simulated clock delays, even at very low clock rates.
void throttle(uint64_t cycles,uint64_t hz) {
    uint64_t target=cycles*1000/hz;
    Uint32 elapsed=SDL_GetTicks()-host->started;
    if (target>elapsed) wait(unsigned(target-elapsed));
}

void write(unsigned char c) {
    // ntvcm -k emits CP437 line art. libvterm expects UTF-8.
    const char *glyph=nullptr;
    switch (c) {
        case 0xcd: glyph="═"; break;
        case 0xba: glyph="║"; break;
        case 0xc9: glyph="╔"; break;
        case 0xbb: glyph="╗"; break;
        case 0xc8: glyph="╚"; break;
        case 0xbc: glyph="╝"; break;
        case 0xdf: glyph="▀"; break;
        case 0xdb: glyph="█"; break;
        case 0xdc: glyph="▄"; break;
    }
    if (glyph) host->term.feed(glyph,strlen(glyph));
    else {
        char byte=c<128 ? char(c) : '?';
        host->term.feed(&byte,1);
    }
}

// Only translated terminal sequences and BDOS line editing use this path.
// Emulator diagnostics and performance counters still go to stdout.
void print(const char *format,...) {
    char buf[64];
    va_list args;
    va_start(args,format);
    int n=vsnprintf(buf,sizeof buf,format,args);
    va_end(args);
    if (n>0 && n<int(sizeof buf)) {
        if (buf[n-1]=='\n') {
            buf[n-1]='\r';
            buf[n++]='\n';
        }
        host->term.feed(buf,size_t(n));
    }
}

bool close(bool report) {
    bool finished=host->running;
    if (finished && (report || SDL_GetTicks()-host->started<500))
        host->term.report();
    host.reset();
    return finished;
}
} // namespace kaypro
