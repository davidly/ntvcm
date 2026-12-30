// The embedded build runs CP/M and SDL on the same thread.
#pragma once
#include <stdint.h>
namespace kaypro {
    bool open();
    bool pump();
    bool ready();
    int read();
    void throttle(uint64_t cycles,uint64_t hz);
    void wait(unsigned ms);
    void write(unsigned char c);
    void print(const char *format,...);
    bool close(bool report);
}
