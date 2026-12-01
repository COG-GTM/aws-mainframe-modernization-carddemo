/*
 * Minimal in-process CICS for exercising CardDemo online programs under
 * GnuCOBOL after translate.py has turned their EXEC CICS commands into
 * CALLs. It models VSAM KSDS browse semantics (STARTBR GTEQ, READNEXT,
 * READPREV, ENDBR), BMS SEND/RECEIVE and pseudo-conversational RETURN.
 *
 * A command issued without RESP that raises a condition ends the task
 * the way CICS does by default: abend AEIP for INVREQ, AEIM for NOTFND,
 * AEIL for ENDFILE.
 *
 * Usage: cicsrun PROGRAM STEP...
 *   STEP is FIRST (initial entry from the menu), ENTER[=key], PF3, PF7
 *   or PF8. Each step runs as its own task (a forked process, so working
 *   storage starts fresh); the COMMAREA it returns feeds the next step.
 *   Dataset NAME is loaded from the file in $CICS_FILE_NAME, one
 *   fixed-length record per line.
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/wait.h>
#include <unistd.h>

#include <libcob.h>

enum { NORMAL = 0, NOTFND = 13, INVREQ = 16, ENDFILE = 20 };
enum { MAXCA = 32767, MAXDS = 8 };

struct shared {
    int calen;
    char ca[MAXCA];
};

struct dataset {
    char name[9];
    int n, keylen;
    char **recs;
    int *lens;
    int active, fresh, pos, cur, lastdir;
};

static struct shared *g_sh;
static struct dataset g_ds[MAXDS];
static int g_nds;
static char g_aid;
static const char *g_input;

static void trim(char *dst, const char *src, int n)
{
    memcpy(dst, src, n);
    dst[n] = '\0';
    for (int i = n - 1; i >= 0 && dst[i] == ' '; i--)
        dst[i] = '\0';
}

static int keylen_cmp;
static int reccmp(const void *a, const void *b)
{
    return memcmp(*(char *const *)a, *(char *const *)b, keylen_cmp);
}

static struct dataset *dataset(const char *name8, int keylen)
{
    char name[9], env[32];
    trim(name, name8, 8);
    for (int i = 0; i < g_nds; i++)
        if (strcmp(g_ds[i].name, name) == 0)
            return &g_ds[i];

    struct dataset *d = &g_ds[g_nds++];
    memset(d, 0, sizeof *d);
    strcpy(d->name, name);
    d->keylen = keylen;
    snprintf(env, sizeof env, "CICS_FILE_%s", name);
    const char *path = getenv(env);
    FILE *f = path ? fopen(path, "r") : NULL;
    if (!f) {
        fprintf(stderr, "cicsstub: set %s to a readable file\n", env);
        exit(2);
    }
    char *line = NULL;
    size_t cap = 0;
    ssize_t len;
    while ((len = getline(&line, &cap, f)) > 0) {
        while (len > 0 && (line[len - 1] == '\n' || line[len - 1] == '\r'))
            len--;
        if (len == 0)
            continue;
        d->recs = realloc(d->recs, (d->n + 1) * sizeof *d->recs);
        d->recs[d->n] = calloc(len + keylen + 1, 1);
        memset(d->recs[d->n], ' ', len + keylen);
        memcpy(d->recs[d->n], line, len);
        d->n++;
    }
    free(line);
    fclose(f);
    keylen_cmp = keylen;
    qsort(d->recs, d->n, sizeof *d->recs, reccmp);
    return d;
}

static void condition(const char *cmd, int resp, int resp2, int *out_resp,
                      int *out_resp2, const int *hasresp)
{
    *out_resp = resp;
    *out_resp2 = resp2;
    if (resp == NORMAL || *hasresp)
        return;
    const char *abcode = resp == INVREQ ? "AEIP" :
                         resp == NOTFND ? "AEIM" :
                         resp == ENDFILE ? "AEIL" : "AEI?";
    printf("ABEND %s: EXEC CICS %s raised RESP=%d RESP2=%d "
           "and the program has no RESP option\n",
           abcode, cmd, resp, resp2);
    fflush(stdout);
    _exit(3);
}

static void fill(char *into, int len, const char *rec, int reclen)
{
    memset(into, ' ', len);
    memcpy(into, rec, reclen < len ? reclen : len);
}

void CICSEIB(short *calen, char *aid)
{
    *calen = (short)g_sh->calen;
    *aid = g_aid;
}

int CICSSTARTBR(char *ds, char *key, int *keylen, int *resp, int *resp2,
                int *hasresp)
{
    struct dataset *d = dataset(ds, *keylen);
    if (d->active) {
        condition("STARTBR", INVREQ, 33, resp, resp2, hasresp);
        return 0;
    }
    int allff = 1;
    for (int i = 0; i < *keylen; i++)
        allff &= (unsigned char)key[i] == 0xFF;
    int pos = 0;
    while (pos < d->n && memcmp(d->recs[pos], key, *keylen) < 0)
        pos++;
    if (pos == d->n && !allff) {
        condition("STARTBR", NOTFND, 80, resp, resp2, hasresp);
        return 0;
    }
    d->active = 1;
    d->fresh = 1;
    d->pos = pos;
    d->lastdir = 0;
    condition("STARTBR", NORMAL, 0, resp, resp2, hasresp);
    return 0;
}

static int browse(const char *cmd, int dir, char *ds, char *into, int *len,
                  char *key, int *keylen, int *resp, int *resp2,
                  int *hasresp)
{
    struct dataset *d = dataset(ds, *keylen);
    if (!d->active) {
        condition(cmd, INVREQ, 34, resp, resp2, hasresp);
        return 0;
    }
    if (d->fresh) {
        d->fresh = 0;
        if (dir < 0 && (d->pos == d->n ||
                        memcmp(d->recs[d->pos], key, *keylen) != 0)) {
            if (d->pos == d->n) {
                d->cur = d->n - 1;
            } else {
                condition(cmd, NOTFND, 0, resp, resp2, hasresp);
                return 0;
            }
        } else {
            d->cur = d->pos;
        }
    } else if (d->lastdir == dir) {
        d->cur += dir;
    }
    d->lastdir = dir;
    if (d->cur < 0 || d->cur >= d->n) {
        condition(cmd, ENDFILE, 0, resp, resp2, hasresp);
        return 0;
    }
    const char *rec = d->recs[d->cur];
    fill(into, *len, rec, (int)strlen(rec));
    memcpy(key, rec, *keylen);
    condition(cmd, NORMAL, 0, resp, resp2, hasresp);
    return 0;
}

int CICSREADNEXT(char *ds, char *into, int *len, char *key, int *keylen,
                 int *resp, int *resp2, int *hasresp)
{
    return browse("READNEXT", 1, ds, into, len, key, keylen, resp, resp2,
                  hasresp);
}

int CICSREADPREV(char *ds, char *into, int *len, char *key, int *keylen,
                 int *resp, int *resp2, int *hasresp)
{
    return browse("READPREV", -1, ds, into, len, key, keylen, resp, resp2,
                  hasresp);
}

int CICSENDBR(char *ds, int *resp, int *resp2, int *hasresp)
{
    struct dataset *d = dataset(ds, 0);
    if (!d->active) {
        condition("ENDBR", INVREQ, 35, resp, resp2, hasresp);
        return 0;
    }
    d->active = 0;
    condition("ENDBR", NORMAL, 0, resp, resp2, hasresp);
    return 0;
}

int CICSSEND(char *map)
{
    char name[9];
    trim(name, map, 8);
    printf("SEND MAP(%s)\n", name);
    return 0;
}

int CICSRECEIVE(char *into, int *len, int *resp, int *resp2, int *hasresp)
{
    memset(into, 0, *len);
    condition("RECEIVE", NORMAL, 0, resp, resp2, hasresp);
    return 0;
}

int CICSINPUT(char *field, int *len)
{
    if (g_input) {
        memset(field, ' ', *len);
        size_t n = strlen(g_input);
        memcpy(field, g_input, n < (size_t)*len ? n : (size_t)*len);
    }
    return 0;
}

static void keep_commarea(const char *ca, const int *len)
{
    g_sh->calen = *len;
    memcpy(g_sh->ca, ca, *len);
}

int CICSRETURN(char *transid, char *ca, int *len)
{
    printf("RETURN TRANSID(%.4s)\n", transid);
    keep_commarea(ca, len);
    return 0;
}

int CICSXCTL(char *program, char *ca, int *len)
{
    char name[9];
    trim(name, program, 8);
    printf("XCTL PROGRAM(%s)\n", name);
    keep_commarea(ca, len);
    return 0;
}

extern int COTRN00C(void *);
extern int COUSR00C(void *);

static const struct {
    const char *name;
    int (*entry)(void *);
} programs[] = {{"COTRN00C", COTRN00C}, {"COUSR00C", COUSR00C}};

int main(int argc, char **argv)
{
    if (argc < 3) {
        fprintf(stderr, "usage: %s PROGRAM STEP...\n", argv[0]);
        return 2;
    }
    cob_init(0, NULL);
    int (*program)(void *) = NULL;
    for (size_t i = 0; i < sizeof programs / sizeof *programs; i++)
        if (strcmp(programs[i].name, argv[1]) == 0)
            program = programs[i].entry;
    if (!program) {
        fprintf(stderr, "unknown program %s\n", argv[1]);
        return 2;
    }

    g_sh = mmap(NULL, sizeof *g_sh, PROT_READ | PROT_WRITE,
                MAP_SHARED | MAP_ANONYMOUS, -1, 0);
    memset(g_sh->ca, ' ', MAXCA);
    g_sh->calen = MAXCA;

    for (int i = 2; i < argc; i++) {
        char *step = argv[i], *eq = strchr(step, '=');
        g_input = eq ? eq + 1 : NULL;
        if (strncmp(step, "FIRST", 5) == 0 || strncmp(step, "ENTER", 5) == 0)
            g_aid = 0x7D;
        else if (strcmp(step, "PF3") == 0)
            g_aid = '3';
        else if (strcmp(step, "PF7") == 0)
            g_aid = '7';
        else if (strcmp(step, "PF8") == 0)
            g_aid = '8';
        else {
            fprintf(stderr, "unknown step %s\n", step);
            return 2;
        }
        printf("=== %s\n", step);
        fflush(stdout);
        pid_t pid = fork();
        if (pid == 0) {
            program(g_sh->ca);
            fflush(stdout);
            _exit(0);
        }
        int status;
        waitpid(pid, &status, 0);
        if (!WIFEXITED(status) || WEXITSTATUS(status) != 0)
            return 3;
    }
    return 0;
}
