# with RSS
#g++ -ggdb -Og -D NTVCM_RSS_SUPPORT -D DEBUG -I . ntvcm.cxx x80.cxx -lssl -lcrypto -o ntvcm  -static

# without RSS
g++ -ggdb -O3 -D DEBUG -I . ntvcm.cxx x80.cxx -o ntvcm
