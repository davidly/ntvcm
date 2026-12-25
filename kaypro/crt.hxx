// Portable rasterizer. Output is top-down 0x00RRGGBB.
#pragma once
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdint>
#include <vector>

struct Cell {
    char16_t ch;
    bool inverse, underline;
};
using Screen = std::array<Cell, 80 * 24>;

class CRT {
public:
    static constexpr int width = 1280, height = 960;
private:
    // The 81-146A has active-low dots and two blank scanlines per row.
    static constexpr int pad = 12, w = 560 + 2*pad, h = 240 + 2*pad;
    const uint8_t *rom;
    std::vector<float> dots, halo, scratch;
    struct Sample {
        int offset;
        float dx, dy, beam, gain;
        uint32_t glass;
    };
    std::vector<Sample> map;
    std::vector<uint32_t> frame;

    static uint32_t rgb(float r, float g, float b) {
        auto channel = [](float v) { return uint32_t(std::clamp(v, 0.f, 255.f)); };
        return (channel(r)<<16) | (channel(g)<<8) | channel(b);
    }

    static Sample optics(int x, int y) {
        float u = (x+.5f)*2/width-1, v = (y+.5f)*2/height-1;
        float r2 = u*u+v*v;
        float grain = ((uint32_t(x+y*width)*2654435761u >> 24)-127.f)/128;
        // Rounded aperture and a bevel catching light from above.
        float a = std::abs(u)*640-554+13*v*v, b = std::abs(v)*480-395+14*u*u;
        float ax = std::max(a,0.f), by = std::max(b,0.f);
        float d = std::sqrt(ax*ax+by*by)+std::min(std::max(a,b),0.f)-60;
        if (d >= 0) {
            float normal = (ax*(u>0 ? .4f : -.4f)+by*(v>0 ? 1.f : -1.f))/60;
            float shade = d<4 ? 8.f : d<19 ? 28+15*normal+(d-11)*.7f :
                          d<21 ? 49-13*normal : 37-4*v;
            shade += grain*2;
            return {-1,0,0,0,0,rgb(shade,shade+2,shade+2)};
        }
        float edge = std::min(1.f,-d/34);
        float sheen = std::exp(-4*(v+.83f)*(v+.83f)-2*(u+.45f)*(u+.45f));
        float light = (1-.32f*r2+sheen)*edge;
        uint32_t base = rgb(4+light*9+grain,7+light*19+grain,6+light*13+grain);

        // Inverse deflection. Outer rows bow upward/downward at their centers.
        float sx = pad+279.5f+u*(300+12*r2);
        float sy = pad+119.5f+v*(131+5*r2);
        if (sx<0 || sy<0 || sx>=w-1 || sy>=h-1)
            return {-1,0,0,0,0,base};
        float dx = sx-int(sx), dy = sy-int(sy);
        float beam = .87f+.13f*std::cos(6.2831853f*sy);
        return {int(sy)*w+int(sx),dx,dy,beam,1-.13f*r2,base};
    }

    int pattern(char16_t ch, int line) const {
        // ntvcm -k maps Kaypro graphics to CP437 box drawing and blocks.
        switch (ch) {
            case u'═': case u'─': return line==4 ? 127 : 0;
            case u'║': case u'│': return 8;
            case u'╔': case u'┌': return line==4 ? 15 : line>4 ? 8 : 0;
            case u'╗': case u'┐': return line==4 ? 120 : line>4 ? 8 : 0;
            case u'╚': case u'└': return line==4 ? 15 : line<4 ? 8 : 0;
            case u'╝': case u'┘': return line==4 ? 120 : line<4 ? 8 : 0;
            case u'█': return 127;
            case u'▀': return line<5 ? 127 : 0;
            case u'▄': return line>=5 ? 127 : 0;
        }
        if (!ch || line>=8) return 0;
        if (ch>127) ch='?';
        return (~rom[1024+8*ch+line]&31)<<1;
    }

    // Diffusion through the faceplate, in dot coordinates.
    void blur(const std::vector<float>& src, int radius) {
        for (int i=radius; i<w*h-radius; ++i) {
            float sum=0;
            for (int j=-radius; j<=radius; ++j) sum+=src[i+j];
            scratch[i]=sum/(2*radius+1);
        }
        for (int i=radius*w; i<w*(h-radius); ++i) {
            float sum=0;
            for (int j=-radius; j<=radius; ++j) sum+=scratch[i+j*w];
            halo[i]=sum/(2*radius+1);
        }
    }

    static float sample(const float *p, float x, float y) {
        return (p[0]*(1-x)+p[1]*x)*(1-y)+(p[w]*(1-x)+p[w+1]*x)*y;
    }

public:
    explicit CRT(const uint8_t *font) : rom(font), dots(w*h), halo(w*h), scratch(w*h),
        map(width*height), frame(width*height) {
        for (int y=0; y<height; ++y)
            for (int x=0; x<width; ++x)
                map[y*width+x]=optics(x,y);
    }

    const uint32_t *render(const Screen& screen, int cursor) {
        for (int i=0; i<80*24; ++i) {
            Cell c=screen[i];
            for (int y=0; y<10; ++y) {
                int bits = c.underline && y==8 ? 127 : pattern(c.ch,y);
                if (c.inverse != (i==cursor)) bits ^= 127;
                int pos=(pad+i/80*10+y)*w+pad+i%80*7;
                for (int x=0; x<7; ++x) dots[pos+x]=float((bits>>(6-x))&1);
            }
        }
        blur(dots,1);
        blur(halo,2);
        for (size_t i=0; i<map.size(); ++i) {
            const Sample& p=map[i];
            uint32_t bg=p.glass;
            frame[i]=bg;
            if (p.offset<0) continue;
            float glow=sample(&halo[p.offset],p.dx,p.dy);
            float spot=sample(&dots[p.offset],p.dx,p.dy);
            if (glow+spot==0) continue;
            float core=std::sqrt(spot)*p.beam*p.gain;
            float green=core*265+glow*98;
            frame[i]=rgb((bg>>16)+core*core*96+glow*12,
                         ((bg>>8)&255)+green,(bg&255)+green*.38f);
        }
        return frame.data();
    }
};
