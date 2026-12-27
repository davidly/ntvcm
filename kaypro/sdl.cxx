static constexpr char title[]="Kaypro II", emulator[]="ntvcm";
static constexpr int initialRows=24;
static constexpr bool dos=false;
static void prepare() {}
#ifdef KAYPRO_SMOKE
#include "smoke.hxx"
#endif
#include "sdl_host.hxx"

static void receive(Terminal& term,const char *data,size_t len) {
    term.feed(data,len);
}

static Cell decode(const VTermScreenCell& c) {
    return {char16_t(c.chars[0] ? c.chars[0] : ' '),bool(c.attrs.reverse),bool(c.attrs.underline)};
}

static const uint32_t *draw(CRT& crt,const Screen& cells,int,int cursor) {
    return crt.render(cells,cursor);
}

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
        case SDLK_BACKSPACE: return "\x7f";
        case SDLK_ESCAPE: return "\x1b";
        case SDLK_TAB: return "\t";
        case SDLK_UP: return "\x1b[A";
        case SDLK_DOWN: return "\x1b[B";
        case SDLK_RIGHT: return "\x1b[C";
        case SDLK_LEFT: return "\x1b[D";
        case SDLK_PAGEUP: return "\x1b[5~";
        case SDLK_PAGEDOWN: return "\x1b[6~";
        case SDLK_DELETE: return "\x1b[3~";
    }
    return {};
}

int main(int argc,char **argv) {
    bool help=argc==1, report=false;
    for (int i=1;i<argc && argv[i][0]=='-';++i) {
        // Windows ntvcm accepts -C. The SDL terminal is always 80x24.
        if (!strcmp(argv[i],"-C")) {
            std::move(argv+i+1,argv+argc+1,argv+i);
            --argc;
            --i;
            continue;
        }
        if (!strcmp(argv[i]+1,"?") || !strcmp(argv[i]+1,"V")) help=true;
        if (!strcmp(argv[i]+1,"p")) report=true;
    }
    return launch(argc,argv,help,report,false);
}
