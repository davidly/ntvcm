// Shared by the Win32 and SDL Kaypro frontends. Coordinates are in CRT pixels.
#pragma once
#include "crt.hxx"
#include <string_view>

class KayproKeyboard {
public:
    static constexpr int width=CRT::width, height=400;
    static constexpr int total=CRT::height+height;
    bool visible=true;

private:
    enum { Shift=128, Control, Caps, Up, Down, Left, Right };
    struct Key {
        int x,y,w,h,code,shifted;
        const char *label;
        bool keypad() const { return x>=990; }
        bool mainReturn() const { return code==13 && !keypad(); }
    };
    std::vector<Key> keys;
    std::vector<uint32_t> pixels;
    bool shift=false, ctrl=false, caps=false, dirty=true;
    int pressed=-1;

    // Horizontal positions in quarter keys. The key pitch is 56 x 60.
    void add(int col,int row,int code,const char *label=nullptr,int span=4,int rows=1,int shifted=0) {
        keys.push_back({38+14*col,20+60*row,14*span,60*rows,code,shifted,label});
    }
    void row(int col,int y,const char *plain,const char *upper=nullptr) {
        for (; *plain; ++plain,col+=4)
            add(col,y,*plain,nullptr,4,1,upper ? *upper++ : 0);
    }

    void box(int x,int y,int w,int h,uint32_t color,int radius=0) {
        for (int i=0;i<h;++i) {
            int d=std::max(0,radius-std::min(i,h-1-i));
            int inset=radius-int(std::sqrt(radius*radius-d*d));
            std::fill_n(pixels.data()+(y+i)*width+x+inset,w-2*inset,color);
        }
    }
    // Use the same character generator as the CRT, with solid ink on the keys.
    void text(const uint8_t *rom,int x,int y,std::string_view s,int size,uint32_t ink,bool logo=false) {
        int length=int(s.size());
        bool compact=size==2 && length>=4 && length<=5;
        int advance=compact ? 9 : 6*size;
        x-=(length*advance-size)/2;
        for (char c : s) {
            for (int i=0;i<8;++i) {
                int bits=~rom[1024+8*int(c)+i];
                for (int j=0;j<5;++j)
                    if (bits&(16>>j)) {
                        int pos=compact ? (j*3+1)/2 : j*size;
                        box(x+pos+(logo ? (7-i) : 0),y+i*size,size+int(logo),size,ink);
                    }
            }
            x+=advance;
        }
    }

    void drawKey(const uint8_t *rom,const Key& k,bool down) {
        bool pad=k.keypad();
        int x=k.x,y=k.y,w=k.w,h=k.h;
        box(x,y,w,h,0x121417);
        box(x+1,y+2,w-2,h-3,pad ? 0x11353d : 0x08090c,5);
        y+=down ? 6 : 1;
        box(x+2,y,w-4,h-9,pad ? 0x326371 : 0x37393e,6);
        box(x+5,y,w-10,h-13,pad ? 0x65939a : 0x626469,6);
        box(x+5,y+2,w-10,h-15,down ? 0x956321 : pad ? 0x206073 : 0x24252b,6);
        box(x+8,y+4,w-16,h-20,down ? 0xb27626 : pad ? 0x276a79 : 0x2d2e34,5);
        // Join the two hit regions of the stepped Return key.
        if (k.mainReturn() && *k.label) {
            box(x+w-54,y-22,52,34,0x37393e);
            box(x+w-51,y-22,46,34,down ? 0x956321 : 0x24252b);
            box(x+w-48,y-22,40,34,down ? 0xb27626 : 0x2d2e34);
        }
        int cx=x+w/2, cy=y+(h-12)/2;
        uint32_t ink=down ? 0xffffff : 0xfff4d8;
        if (k.code>=Up) {
            int dx=(k.code==Right)-(k.code==Left),dy=(k.code==Down)-(k.code==Up);
            for (int i=-11;i<=11;++i) {
                box(cx+i*dx-1,cy+i*dy-1,3,3,ink);
                if (i>=3) for (int side : {-1,1})
                    box(cx+i*dx+side*(11-i)*dy-1,cy+i*dy+side*(11-i)*dx-1,3,3,ink);
            }
        } else if (k.code==13 && pad) {
            int line=cy-44;
            for (char c : std::string_view("ENTER")) {
                char glyph[]={c,0};
                text(rom,cx,line,glyph,2,ink);
                line+=18;
            }
        } else if (k.label) {
            std::string_view label=k.label;
            auto split=label.find(' ');
            if (split!=std::string_view::npos) {
                text(rom,cx,cy-17,label.substr(0,split),2,ink);
                text(rom,cx,cy+1,label.substr(split+1),2,ink);
            } else text(rom,cx,cy-8,k.label,2,ink);
        } else {
            char letter[]={char(k.code),0};
            if (k.shifted) {
                text(rom,cx,cy+2,letter,2,ink);
                letter[0]=char(k.shifted);
                text(rom,cx,cy-18,letter,2,ink);
            } else text(rom,cx,cy-12,letter,3,ink);
        }
    }

public:
    KayproKeyboard() : pixels(width*height) {
        for (int i=0;i<4;++i) add(48+4*i,0,Up+i);
        add(4,1,27,"ESC");
        row(8,1,"1234567890-=`","!@#$%^&*()_+~");
        add(60,1,8,"BACK SPACE");
        add(4,2,9,"TAB",6);
        row(10,2,"QWERTYUIOP");
        row(50,2,"[]","{}");
        add(58,2,13,"",4);
        add(62,2,127,"DEL");
        add(0,3,Control,"CTRL");
        add(4,3,Caps,"CAPS LOCK",7);
        row(11,3,"ASDFGHJKL");
        row(47,3,";'",":\"");
        add(55,3,13,"RETURN",7);
        row(62,3,"\\","|");
        add(4,4,Shift,"SHIFT",8);
        row(12,4,"ZXCVBNM");
        row(40,4,",./","<>?");
        add(52,4,Shift,"SHIFT",8);
        add(60,4,10,"LINE FEED");
        add(12,5,32,"",40);
        row(70,1,"789-");
        row(70,2,"456,");
        row(70,3,"123");
        add(82,3,13,"",4,2);
        add(70,4,'0',nullptr,8);
        add(78,4,'.');
    }

    int viewHeight() const { return visible ? total : CRT::height; }
    int fitWidth(int w,int h) const { return std::min({width,w*9/10,h*9/10*width/viewHeight()}); }
    void release() {
        if (pressed!=-1) dirty=true;
        pressed=-1;
    }
    void reset() {
        release();
        shift=ctrl=false;
        dirty=true;
    }
    void toggle() { visible=!visible; reset(); }

    // Return a CP/M character or -1 for a modifier or a miss.
    int press(int x,int y) {
        if (!visible) return -1;
        y-=CRT::height;
        for (int i=0;i<int(keys.size());++i) {
            const auto& k=keys[i];
            if (x<k.x || y<k.y || x>=k.x+k.w || y>=k.y+k.h) continue;
            dirty=true;
            int c=k.code;
            if (c==Shift) { shift=!shift; return -1; }
            if (c==Control) { ctrl=!ctrl; return -1; }
            if (c==Caps) { caps=!caps; return -1; }
            pressed=i;
            if (c>=Up) c="EXSD"[c-Up]-'@'; // ntvcm's WordStar cursor codes
            else if (c>='A' && c<='Z') {
                if (shift==caps && !ctrl) c+='a'-'A';
            } else if (shift && k.shifted) c=k.shifted;
            if (ctrl && ((c>='@' && c<='_') || c==' ')) c&=31;
            shift=ctrl=false;
            return c;
        }
        return -1;
    }

    const uint32_t *render(const uint8_t *rom) {
        if (!dirty) return pixels.data();
        dirty=false;
        for (int y=0;y<height;++y) {
            int shade=220-y/12+(y%3==0 ? 2 : 0);
            box(0,y,width,1,shade*0x010101-3);
        }
        box(0,0,width,5,0x484944);
        box(0,height-9,width,9,0x585951);
        box(0,height-4,width,4,0x1d2830);
        box(15,15,width-30,height-32,0xf5f3e9,18);
        box(18,18,width-36,height-38,0xc6c6bf,15);
        box(988,16,3,height-34,0xf5f3e9);
        text(rom,168,36,"KAYPRO II",4,0x202128,true);
        for (int i=0;i<int(keys.size());++i) {
            int c=keys[i].code;
            drawKey(rom,keys[i],i==pressed ||
                    (keys[i].mainReturn() && pressed>=0 && keys[pressed].mainReturn()) ||
                    (c==Shift && shift) ||
                    (c==Control && ctrl) || (c==Caps && caps));
        }
        return pixels.data();
    }
};
