/* ps_abi_version, ps_init and ps_exit: the three functions of libpokesim.so that are C, because the Haskell runtime must be running before any
 * Haskell export can be called. See include/pokesim.h. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <pthread.h>

#include "HsFFI.h"
#include "Rts.h"

#include "pokesim.h"
#include "pokesim_snapshot.h"

/* cabal does not rebuild this file when only include/pokesim.h changes, so a library built after a version bump would keep reporting the old one. Bumping
 * PS_ABI_VERSION therefore means editing this line too (the new number), which recompiles the file and states the version this source was written for. */
_Static_assert(PS_ABI_VERSION == 7, "edit this assertion together with PS_ABI_VERSION in include/pokesim.h");

/* 0: not started, 1: running, 2: shut down (GHC cannot start the runtime again in the same process) */
static int ps_state = 0;
static pthread_mutex_t ps_lock = PTHREAD_MUTEX_INITIALIZER;

/* Needs no runtime: a host can check the version before it starts one. */
int32_t ps_abi_version(void)
{
    return PS_ABI_VERSION;
}

/* Needs no runtime either: the layout is a constant of pokesim_snapshot.h (a property of the test suite checks it against the Haskell module). */
int32_t ps_snapshot_words(void)
{
    return PS_SNAP_WORDS;
}

int32_t ps_init(const char *rts_opts)
{
    int32_t status = PS_OK;
    pthread_mutex_lock(&ps_lock);
    if (ps_state == 0) {
        static char progname[] = "pokesim";
        char *argv_storage[2] = { progname, NULL };
        char **argv = argv_storage;
        int argc = 1;
        /* The runtime must not take the process's signals (SIGINT belongs to the host, such as Python). The caller's options
         * follow, so that they can still change anything else. */
        static const char base[] = "--install-signal-handlers=no ";
        size_t n = sizeof base + (rts_opts ? strlen(rts_opts) : 0);
        char *opts = (char *) malloc(n);
        if (opts == NULL) {
            status = PS_ERR_INTERNAL;
        } else {
            snprintf(opts, n, "%s%s", base, rts_opts ? rts_opts : "");
            RtsConfig conf = defaultRtsConfig;
            conf.rts_opts_enabled = RtsOptsAll;
            conf.rts_opts = opts; /* kept for the life of the process: the runtime reads it again */
            hs_init_ghc(&argc, &argv, conf);
            ps_state = 1;
        }
    } else if (ps_state == 2) {
        status = PS_ERR_INTERNAL;
    }
    pthread_mutex_unlock(&ps_lock);
    return status;
}

void ps_exit(void)
{
    pthread_mutex_lock(&ps_lock);
    if (ps_state == 1) {
        hs_exit();
        ps_state = 2;
    }
    pthread_mutex_unlock(&ps_lock);
}
