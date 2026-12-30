// Compiled only into the temporary smoke-test frontend.
#pragma once
#include <SDL.h>
#include <cstdio>
#include "keyboard.hxx"
#include <cassert>

static void checkKeyboard() {
    KayproKeyboard k;
    auto tap=[&](int x,int y,int expected){
        int actual=k.press(x,CRT::height+y);
        assert(actual==expected);
        k.release();
    };
    tap(612,230,'k');
    tap(144,290,-1); tap(178,110,'!'); tap(178,110,'1');
    tap(66,230,-1); tap(612,230,11); tap(612,230,'k');
    tap(140,230,-1); tap(612,230,'K'); tap(140,230,-1);
    const int arrows[]={5,24,19,4};
    for (int i=0;i<4;++i) tap(738+56*i,50,arrows[i]);
    tap(906,110,8); tap(934,170,127);
    tap(878,170,13); tap(850,230,13);
    tap(906,290,10); tap(508,350,32);
    tap(1074,290,'0'); tap(1046,110,'7'); tap(1214,290,13);
    tap(144,290,-1); k.toggle(); tap(612,230,-1); k.toggle(); tap(612,230,'k');
}

static bool smokePoll(SDL_Window *window, SDL_Event *out) {
    if (SDL_PollEvent(out)) return true;
    enum Stage { initial, fullscreen, restored, hidden, shown, shift, letter, guest };
    static Stage stage=initial;
    static Uint32 start=SDL_GetTicks();
    static int width, height;
    Uint32 elapsed=SDL_GetTicks()-start;
    if (elapsed>8000) {
        const char *steps[]={"initial window","fullscreen","window restoration",
                             "hidden keyboard","visible keyboard","Shift","K","guest exit"};
        int actualW,actualH;
        SDL_GetWindowSize(window,&actualW,&actualH);
        fprintf(stderr,"Timed out waiting for %s (%dx%d, initial %dx%d, flags %x)\n",
                steps[stage],actualW,actualH,width,height,SDL_GetWindowFlags(window));
        out->type=SDL_QUIT;
        return true;
    }
    if (stage==guest || elapsed<400) return false;

    int w,h,lw,lh;
    SDL_GetWindowSize(window,&w,&h);
    SDL_RenderGetLogicalSize(SDL_GetRenderer(window),&lw,&lh);
    if (lw!=CRT::width || lh!=(stage==hidden ? CRT::height : KayproKeyboard::total)) return false;
    // Cocoa can round the restored window dimensions by one point.
    bool restoredSize=SDL_abs(w-width)<=1 && SDL_abs(h-height)<=1;
    bool full=SDL_GetWindowFlags(window)&SDL_WINDOW_FULLSCREEN;
    if (stage==initial) {
        if (full || w<=0 || h<=0) return false;
        checkKeyboard();
        width=w;
        height=h;
    } else if (stage==fullscreen) {
        if (!full || (w==width && h==height)) return false;
    } else if (stage==hidden) {
        if (full || (w==width && h==height)) return false;
    } else if (full || !restoredSize) return false;

    SDL_Event event{};
    if (stage==shown) {
        event.type=SDL_TEXTINPUT;
        event.text.windowID=SDL_GetWindowID(window);
        event.text.text[0]='a';
    } else if (stage==shift || stage==letter) {
        event.type=SDL_MOUSEBUTTONDOWN;
        event.button.button=SDL_BUTTON_LEFT;
        event.button.x=stage==shift ? 142 : 612;
        event.button.y=stage==shift ? 1250 : 1190;
    } else {
        event.type=SDL_KEYDOWN;
        event.key.windowID=SDL_GetWindowID(window);
        event.key.state=SDL_PRESSED;
        event.key.keysym.sym=stage==restored || stage==hidden ? SDLK_F10 : SDLK_F11;
    }
    stage=Stage(stage+1);
    *out=event;
    start=SDL_GetTicks();
    return true;
}
