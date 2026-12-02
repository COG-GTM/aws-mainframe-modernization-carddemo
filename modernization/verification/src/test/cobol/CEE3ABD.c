/*
 * Reference-only stand-in for the Language Environment service CEE3ABD (s4.2 golden-set harness):
 * CALL 'CEE3ABD' USING ABCODE (PIC S9(9) BINARY, big-endian), TIMING. Reports the user abend and ends the run with
 * condition code 16, as the batch framework does for an abend (ReturnCode.ABEND).
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

int CEE3ABD(unsigned char *abcode, unsigned char *timing)
{
    int32_t code = (int32_t) (((uint32_t) abcode[0] << 24) | ((uint32_t) abcode[1] << 16)
                            | ((uint32_t) abcode[2] << 8) | (uint32_t) abcode[3]);
    (void) timing;
    fflush(stdout);
    fprintf(stderr, "CEE3ABD: user abend U%04d\n", (int) code);
    exit(16);
}
