/* Copyright 2026 Blake McBride.  See ../../LICENSE.
 *
 * The Memory Pool System (mps/code, Ravenbrook's, under its own license),
 * compiled whole, as runtime/Makefile does into mps.o, with its ANSI
 * plinth -- the functions through which it reaches the C library -- but
 * a clock of the runtime's own.  The MPS reads the clock at every poll,
 * about every refill of an allocation point, and the ANSI plinth's,
 * clock(), is the CPU time of the whole process, which Linux adds up over
 * every thread at each call: with thousands of threads, each start or end
 * of one took longer than the thread's whole work, and their cost grew
 * with the square of their number (Bugs08 C24).  The clock here is
 * elapsed time, in microseconds, as clock()'s were; the MPS uses it to
 * keep its pauses to their length (DYLAN_MPS_PAUSE) and to judge how
 * long a collection takes, for both of which elapsed time is the measure.
 */

#define CONFIG_PLINTH_NONE
#include "mps.c"

#define mps_clock mps_ansi_clock
#define mps_clocks_per_sec mps_ansi_clocks_per_sec
#include "mpsliban.c"
#undef mps_clock
#undef mps_clocks_per_sec
#include "mpsioan.c"

#include <time.h>

mps_clock_t mps_clock(void)
{
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (mps_clock_t)now.tv_sec * 1000000 + (mps_clock_t)now.tv_nsec / 1000;
}

mps_clock_t mps_clocks_per_sec(void)
{
  return 1000000;
}
