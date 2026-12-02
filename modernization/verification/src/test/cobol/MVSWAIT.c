/*
 * Reference-only GnuCOBOL stand-in for app/asm/MVSWAIT.asm (s4.2 golden-set harness), called by COBSWAIT:
 * CALL 'MVSWAIT' USING MVSWAIT-TIME (PIC 9(8) COMP, big-endian). ASMWAIT BINTVL waits that many hundredths of a
 * second; R15 = 0 on return.
 */
#include <stdint.h>
#include <time.h>

int MVSWAIT(unsigned char *delay)
{
    uint32_t centiseconds = ((uint32_t) delay[0] << 24) | ((uint32_t) delay[1] << 16)
                          | ((uint32_t) delay[2] << 8) | (uint32_t) delay[3];
    struct timespec wait = { (time_t) (centiseconds / 100), (long) (centiseconds % 100) * 10000000L };
    while (nanosleep(&wait, &wait) != 0) {
    }
    return 0;
}
