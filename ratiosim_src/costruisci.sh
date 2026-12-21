#!/bin/bash
set -e
CC=x86_64-w64-mingw32-gcc
CXX=x86_64-w64-mingw32-g++
S=simavr
O=obj
mkdir -p $O
CORES="mega48 mega88 mega168 mega328 mega8 mega16 mega32 mega164 mega324a mega644 mega1284 mega128 mega1280 mega1281 mega2560 mega32u4 tiny13 tiny25 tiny45 tiny85 tiny24 tiny44 tiny84 tiny2313 tiny2313a tiny4313 megax megax4 megax8 megaxu4 tinyx4 tinyx5"
if [ "$1" != "rapido" ]; then
for f in $(ls $S/sim/sim_*.c $S/sim/avr_*.c | grep -v 'sim_elf.c\|sim_dwarf.c\|run_avr'); do $CC -c -O2 -std=gnu99 -w -DNO_COLOR -Iratio -I$S/sim -I$S/cores -I$S $f -o $O/$(basename $f .c).o; done
for c in $CORES; do $CC -c -O2 -std=gnu99 -w -DNO_COLOR -Iratio -I$S/sim -I$S/cores -I$S $S/cores/sim_$c.c -o $O/sim_$c.o; done
fi
for f in ratio/rs_core ratio/rs_parti ratio/rs_tft ratio/rs_audio; do $CC -c -O2 -std=gnu99 -w -Iratio -Ipico -I$S/sim -I$S $f.c -o $O/zz_$(basename $f).o; done
for f in pico/*.cpp; do $CXX -c -O2 -std=c++17 -w -Ipico -Iratio -I$S/sim -I$S $f -o $O/rp_$(basename $f .cpp).o; done
$CXX -shared -o ratiosim.dll $O/*.o -static -static-libgcc -static-libstdc++ -Wl,--exclude-all-symbols -lws2_32
