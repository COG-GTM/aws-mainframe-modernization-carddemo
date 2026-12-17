#include <stdio.h>
#include <stdlib.h>

/*
 * Minimal stub for IBM Language Environment CEE3ABD abend routine so the
 * untouched CBTRN02C.cbl can link and run under GnuCOBOL without edits.
 */
void CEE3ABD(int *abcode, int *timing) {
    int code = (abcode != NULL) ? *abcode : 999;
    int t = (timing != NULL) ? *timing : 0;
    fprintf(stderr, "CEE3ABD invoked: abcode=%d timing=%d\n", code, t);
    exit(code != 0 ? (code & 0xFF) : 99);
}
