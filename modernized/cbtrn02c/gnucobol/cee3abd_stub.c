#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

/*
 * Minimal stub for IBM Language Environment CEE3ABD abend routine so the
 * untouched CBTRN02C.cbl can link and run under GnuCOBOL without edits.
 *
 * Under -std=ibm, COBOL PIC S9(9) BINARY is big-endian; decode bytes explicitly
 * and always exit with 99 so an abend is never mistaken for normal RC 0 or 4.
 */
static int32_t read_be32(const unsigned char *p) {
    uint32_t v = ((uint32_t)p[0] << 24)
               | ((uint32_t)p[1] << 16)
               | ((uint32_t)p[2] << 8)
               | ((uint32_t)p[3]);
    return (int32_t)v;
}

void CEE3ABD(const unsigned char *abcode, const unsigned char *timing) {
    int32_t code = (abcode != NULL) ? read_be32(abcode) : 999;
    int32_t t = (timing != NULL) ? read_be32(timing) : 0;
    fprintf(stderr, "CEE3ABD invoked: abcode=%d timing=%d\n", (int)code, (int)t);
    exit(99);
}
