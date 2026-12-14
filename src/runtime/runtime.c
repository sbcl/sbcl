/*
 * main() entry point for a stand-alone SBCL image
 */

/*
 * This software is part of the SBCL system. See the README file for
 * more information.
 *
 * This software is derived from the CMUCL system, which was
 * written at Carnegie Mellon University and released into the
 * public domain. The software is in the public domain and is
 * provided with absolutely no warranty. See the COPYING and CREDITS
 * files for more information.
 */

#include "genesis/sbcl.h"

#include <stdio.h>
#include <string.h>
#include <ctype.h>
#include <stdarg.h>
#ifndef LISP_FEATURE_WIN32
#include <libgen.h>
#endif
#include <sys/types.h>
#ifndef LISP_FEATURE_WIN32
#include <sys/wait.h>
#endif
#include <stdlib.h>
#include <unistd.h>
#include <sys/file.h>
#include <sys/param.h>
#include <sys/stat.h>
#ifndef LISP_FEATURE_WIN32
#include <sched.h>
#else
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <shellapi.h>
#endif
#include <errno.h>
#include <locale.h>
#include <limits.h>

#include <time.h>
#include <sys/time.h> // for gettimeofday

#include <signal.h>

#include "runtime.h"
#include "globals.h"
#include "os.h"
#include "interr.h"
#include "interrupt.h"
#include "arch.h"
#include "gc.h"
#include "core.h"
#include "lispregs.h"
#include "thread.h"

#include "genesis/static-symbols.h"
#include "genesis/symbol.h"

/* Make a few things callable from a C debugger in #+sb-devel.
 * See tests/runtime-searches.test.sh. */
#ifdef LISP_FEATURE_SB_DEVEL
#define maybe_static
#else
#define maybe_static static
#endif

struct timespec lisp_init_time;

static char libpath[] = "../lib/sbcl";
/*** Lisp initialization consults these. ***/
/* "The" runtime pathname.
 *
 * Our 4 uses of this concept have different tolerances for what makes
 * a usable runtime pathname:
 *
 * running a standalone executable: this can use any accessible
 *   pathname that names the executable. As embedded core search runs
 *   before any possibility of chdir(), a relative pathname can work.
 *
 * saving a standalone executable: for users who chdir(), an absolute
 *   runtime pathname would be best. But if we can't get a usable
 *   absolute runtime pathname, holding onto a relative one will work
 *   for users who don't chdir().
 *
 * the fasl shebang line: we should output an absolute runtime
 *   pathname. (But it's impossible for SBCL to know which one: e.g.,
 *   a user could need it to be /usr/local/bin/sbcl, rather than what
 *   that resolves to, in order to deploy a fasl to machines where
 *   /usr/local/bin/sbcl is a regular file and the build-time resolved
 *   pathname doesn't exist.)
 *
 * movability: this is the trickiest, as it's deriving names for other
 *   files. We don't need an absolute pathname: given "./bin/sbcl", we
 *   should be able to find "./bin/../lib/sbcl/sbcl.core" (modulo odd
 *   OS features). And under unusual symlink arrangements (e.g.,
 *   targeting a content-addressed file organization), we won't
 *   benefit from a resolved pathname as a first choice.  Movability
 *   also wants a deterministic input; some OS & libc interfaces we
 *   have used turn out to be non-deterministic somewhere or other.
 *
 * We've historically tried to have this be a fully-resolved or at
 * least absolute pathname, but that's been unnecessary (and sometimes
 * unhelpful). Our first choice for "the runtime pathname" should be
 * what was supplied as the first argument to execve() to start the
 * program (or what was open()ed for the first argument to fexecve()).
 * That pathname is not standardly available, but it is what
 * search_for_executable() tries to reverse-engineer from argv[0] &
 * environ. It's okay to try to absolutize it, but we shouldn't insist
 * on an absolute pathname. */
char *sbcl_runtime;
/* The directory part of a runtime pathname, used as an input to
 * Lisp's homedir search. */
char *sbcl_runtime_home;
/* A pathname naming the core file, either supplied in argv or found
 * dynamically. Not necessarily absolute. */
char *core_string;
#ifdef LISP_FEATURE_WIN32
    wchar_t
#else
    char
#endif
    **posix_argv;

/* These are just stray globals that get frobbed during runtime
 * startup. */
static os_vm_offset_t embedded_core_offset;
static int merge_core_pages;
static bool disable_lossage_handler_p;

/*
 * helper functions for dealing with command line args
 */

static char *
copied_existing_filename_or_null(char *filename)
{
    struct stat filename_stat;
    if (stat(filename, &filename_stat)) { /* if failure */
        return 0;
    } else {
        return copied_string(filename);
    }
}

/* File system search routines in this file are a bit clearer if they
 * reuse a single buffer for successive candidates. (PATH_MAX+1) is
 * probably derived from an old ambiguity in SUSv2 and earlier. */
#define PATHSZ (PATH_MAX+1)
#ifndef LISP_FEATURE_WIN32
__attribute__((format(printf,2,3)))
#endif
static char *
pathf(char *buffer, const char *fmt, ...)
{
    int end;
    va_list ap;
    va_start(ap, fmt);
    end = vsnprintf(buffer, PATHSZ, fmt, ap);
    va_end(ap);
    if (end < 0) {
        errno = EINVAL; /* arbitrary */
        return NULL;
    }
    /* Nothing in this file ever wants a truncated pathname. */
    if (end >= PATHSZ) {
        errno = ENAMETOOLONG;
        return NULL;
    }
    return buffer;
}

/* When we can't find a core or homedir using dirname(sbcl_runtime),
 * we used to try using dirname(realpath(sbcl_runtime)). But we don't
 * need to resolve all of sbcl_runtime in this case: if sbcl_runtime
 * is foo/sbcl, and its last component is a symlink with target
 * bar/bin/sbcl, and that file is a regular file,
 * dirname(foo/bar/bin/sbcl) should name the same directory as
 * dirname(realpath(foo/sbcl)) [under a typical realpath()
 * implementation, anyhow]. IOW, we only care about getting /a/ name
 * for the directory containing the regular file. So we need only
 * consider if the final component of a pathname is a symlink, and if
 * so, replace it or the whole pathname with the target.
 *
 * This can be expected to perform fewer system calls than realpath(),
 * and can work for a relative pathname when the cwd is
 * inaccessible. But it does make for longer & uglier pathnames if
 * symlink targets start with dot-slash or dot-dot-slash. Non-static
 * because Lisp calls this in homedir search. */
#ifndef LISP_FEATURE_WIN32
/* Destructively tidy a pathname: coalesce consecutive slashes & remove
 * dot components. Don't remove dotdot, since we don't know what a
 * predecessor component means. This is meant to help sb_destpath()
 * avoid exhausting a char[PATH_MAX] buffer. */
maybe_static size_t
tidy_pathname(char *buffer)
{
    char *in = buffer, *out = buffer;
    size_t cend;

    if (in[0] == '/')
        ++out;

    while (in += strspn(in, "/"), *in) {
        cend = strcspn(in, "/");
        if (cend == 1 && *in == '.') {
            in += 1;
            continue;
        }
        if (out > buffer && *(out-1) != '/')
            *(out++) = '/';
        memmove(out, in, cend);
        out += cend;
        in += cend;
    }

    *out = 0;
    return (size_t)(out - buffer);
}

char *
sb_destpath(const char *pathname, char *result)
{
    if (!pathname)
        return NULL;
    if (!result) {
        char buffer[PATHSZ];
        if (sb_destpath(pathname, buffer))
            return copied_string(buffer);
        return NULL;
    }

    char target[PATHSZ];
    ssize_t tlen;
    int symloop_max;

    if (!pathf(result, "%s", pathname))
        return NULL;
    tidy_pathname(result);
    /* If the OS says there is no SYMLOOP_MAX, that's nice for its
     * users, but we gotta do something to prevent cycling. */
    if ((symloop_max = sysconf(_SC_SYMLOOP_MAX)) == -1)
        symloop_max = 32; /* arbitrary */

    for (int i = 0; i <= symloop_max; i++) {
        tlen = readlink(result, target, sizeof(target)-1);
        switch (tlen) {
        case -1:
            if (errno == EINVAL) /* Not a symlink: we're done. */
                return result;
            return NULL;
        case 0:
            /* When a symlink target is empty: a conforming POSIX OS
             * must either fail the pathname resolution, or treat the
             * symlink as denoting a directory. We use this routine
             * for resolving sbcl_runtime, which must name a
             * non-directory, so we need not accept this case. */
            errno = ENOENT;
            return NULL;
        default:
            target[tlen] = 0;
            tlen = tidy_pathname(target);
            /* Another impossible case: if the target was "./" before
             * tidying, tlen will be 0 now. */
            if (tlen == 0) {
                errno = ENOENT;
                return NULL;
            }
            if (target[0] == '/')
                memmove(result, target, tlen+1);
            else {
                char *slash = strrchr(result, '/');
                char *start = (slash) ? slash+1 : result;
                ssize_t prefix_len = (ssize_t)(start - result);
                if (prefix_len + tlen >= PATH_MAX) {
                    /* We could fallback to realpath() if we've seen
                     * targets starting in ../ I guess. */
                    errno = ENAMETOOLONG;
                    return NULL;
                }
                memmove(start, target, tlen+1);
            }
        }
    }
    errno = ELOOP;
    return NULL;
}
#else
/* TODO: Windows symlinks. This routine is currently only used in the
 * fallback cases in core and homedir searches, and the first argument
 * is sbcl_runtime. In that context, I guess there's a chance that we
 * have not found some file relative to argv[0], but might find it
 * relative to sbcl_runtime. (But maybe things should just work
 * differently on Windows? The relationship between argv[0], an
 * absolutized version of argv[0], and GetModuleFileName() may be
 * different enough.) */
char *
sb_destpath(const char *pathname, char *result)
{
    if (!pathname)
        return NULL;
    if (!result) {
        char buffer[PATHSZ];
        if (sb_destpath(pathname, buffer))
            return copied_string(buffer);
        return NULL;
    }

    return pathf(result, "%s", pathname);
}
#endif /* LISP_FEATURE_WIN32 */


/* Convert path to an absolute pathname only if path is relative and
 * absolutizing will yield an accessible pathname. Otherwise return
 * NULL: we only use this for sbcl_runtime, and mean to tolerate the
 * possibility of an inaccessible cwd. */
maybe_static char*
maybe_absolutize(const char *path, char *buffer) {
     /* NULL and "" are not POSIX pathnames, anyhow. */
    if (!path || !(*path))
        return NULL;
    if (!buffer) {
        char buffer[PATHSZ];
        if (!maybe_absolutize(path, buffer))
            return NULL;
        return copied_string(buffer);
    }

#ifndef LISP_FEATURE_WIN32
    if (path[0] == '/')
        return NULL;
    if (!getcwd(buffer, PATHSZ))
        return NULL;
    /* Some Unices are willing to produce an inaccessible cwd. IDK if
     * Windows might do likewise, but we don't call this there. */
    if (access(buffer, X_OK) == -1)
        return NULL;
    size_t len1 = strlen(buffer);
    bool rootp = (len1 == 1 && buffer[0] == '/');
    size_t len2 = strlen(path);
    if ((len1 + len2 + ((rootp)?1:2)) > PATH_MAX)
        return NULL;
    if (!rootp)
        buffer[len1++] = '/';
    strncpy(buffer+len1, path, len2+1);
    tidy_pathname(buffer);
    return buffer;
#else
    char *cp;
    int ret = GetFullPathNameA(path, PATHSZ, buffer, &cp);
    if (ret == 0 || ret >= PATHSZ) {
        /* As this is not a POSIX API function, when it fails, it
         * doesn't set errno. (I'm not sure when it can fail: I think
         * it's more like MERGE-PATHNAMES than getcwd()+<string>.) */
        errno = EINVAL;
        return NULL;
    }
    /* This is the semantic analogue of (path[0]=='/') for Unix. */
    if (strcmp(path, buffer) == 0)
        return NULL;
    return buffer;
#endif /* LISP_FEATURE_WIN32 */
}

/* miscellaneous chattiness */

static void
print_help()
{
    puts(
"Usage: sbcl [runtime-options] [toplevel-options] [user-options]\n\
Common runtime options:\n\
  --help                     Print this message and exit.\n\
  --version                  Print version information and exit.\n\
  --core <filename>          Use the specified core file instead of the default.\n\
  --dynamic-space-size <MiB> Size of reserved dynamic space in megabytes.\n\
  --control-stack-size <MiB> Size of reserved control stack in megabytes.\n\
  --tls-limit                Maximum number of thread-local symbols.\n\
\n\
Common toplevel options:\n\
  --sysinit <filename>       System-wide init-file to use instead of default.\n\
  --userinit <filename>      Per-user init-file to use instead of default.\n\
  --no-sysinit               Inhibit processing of any system-wide init-file.\n\
  --no-userinit              Inhibit processing of any per-user init-file.\n\
  --disable-debugger         Invoke sb-ext:disable-debugger.\n\
  --noprint                  Run a Read-Eval Loop without printing results.\n\
  --script [<filename>]      Skip #! line, disable debugger, avoid verbosity.\n\
  --quit                     Exit with code 0 after option processing.\n\
  --non-interactive          Sets both --quit and --disable-debugger.\n\
Common toplevel options that are processed in order:\n\
  --eval <form>              Form to eval when processing this option.\n\
  --load <filename>          File to load when processing this option.\n\
\n\
User options are not processed by SBCL. All runtime options must\n\
appear before toplevel options, and all toplevel options must\n\
appear before user options.\n\
\n\
For more information please refer to the SBCL User Manual, which\n\
should be installed along with SBCL, and is also available from the\n\
website <http://www.sbcl.org/>.\n");
}

static void
print_version()
{
    printf("SBCL %s\n", SBCL_VERSION_STRING);
}

static void
print_banner()
{
    printf(
"This is SBCL %s, an implementation of ANSI Common Lisp.\n\
More information about SBCL is available at <http://www.sbcl.org/>.\n\
\n\
SBCL is free software, provided as is, with absolutely no warranty.\n\
It is mostly in the public domain; some portions are provided under\n\
BSD-style licenses.  See the CREDITS and COPYING files in the\n\
distribution for more information.\n\
", SBCL_VERSION_STRING);
}

/* See SB-MANUAL:@FINDING-PARTS-OF-SBCL. Returns a malloced copy of
 * the core filename. */
static char *
search_for_core ()
{
    char *env_sbcl_home = getenv("SBCL_HOME");
    char *lookhere;
    char *stem = "/sbcl.core";
    char *core = NULL;
    struct stat filename_stat;

    /* Try $SBCL_HOME/sbcl.core */
    if (env_sbcl_home && *env_sbcl_home &&
        !stat(env_sbcl_home, &filename_stat)) {
        lookhere = (char *) calloc(strlen(env_sbcl_home) +
                                   strlen(stem) +
                                   1,
                                   sizeof(char));
        sprintf(lookhere, "%s%s", env_sbcl_home, stem);
        core = copied_existing_filename_or_null(lookhere);
        free(lookhere);
    }

    /* Try <sbcl-bin-dir>/../lib/sbcl/sbcl.core */
    if (!core) {
        lookhere = (char *) calloc(strlen(sbcl_runtime_home) +
                                   strlen(libpath) +
                                   strlen(stem) +
                                   1,
                                   sizeof(char));
        sprintf(lookhere, "%s%s%s", sbcl_runtime_home, libpath, stem);
        core = copied_existing_filename_or_null(lookhere);
        free(lookhere);
    }

    /* Try <sbcl-bin-dir>/sbcl.core */
    if (!core) {
        lookhere = (char *) calloc(strlen(sbcl_runtime_home) +
                                   strlen(stem) +
                                   1,
                                   sizeof(char));
        sprintf(lookhere, "%s%s", sbcl_runtime_home, stem);
        core = copied_existing_filename_or_null(lookhere);
        free(lookhere);
    }

    /* Try ./sbcl.core */
    if (!core) {
        core = copied_existing_filename_or_null("sbcl.core");
    }

    return core;
}

/* Try to find the path to an executable from argv[0]. */
#ifdef LISP_FEATURE_WIN32
maybe_static char *
search_for_executable(const char *argv0, char *buffer)
{
    /* We probably should do this on Windows, too. I think
     * SearchPathW() is the Win32 routine for it. */
    return NULL;
}
#else /* LISP_FEATURE_WIN32 */
maybe_static char *
search_for_executable(const char *argv0, char *buffer)
{
    if (buffer == NULL) {
        char buffer[PATHSZ];
        if (search_for_executable(argv0, buffer))
            return copied_string(buffer);
        return NULL;
    }
    /* We've always used F_OK here. Should it be X_OK? */
    int accmode = F_OK;
    char const *slash, *start;

    /* Paranoia, but these are possible. */
    if (!argv0 || !(*argv0) || strlen(argv0) > PATH_MAX)
        return NULL;

    /* If argv[0] contains a slash then it's probably an absolute path
     * or relative to the current directory, so check if it exists. */
    if ((slash = strchr(argv0, '/')) != NULL && access(argv0, accmode) == 0)
        return pathf(buffer, "%s", argv0);

    /* Bail on an absolute path which doesn't exist */
    if (argv0[0] == '/')
        return NULL;

    /* Otherwise check if argv[0] exists relative to any directory in
     * PATH. Note that this is deliberately looser than standard POSIX
     * shell rules, because some shells will consult $PATH even for
     * argv0 values containing slashes. */
    start = getenv("PATH");
    while (start) {
        size_t len;
        int len2;
        char const *end;

        end = strchr(start, ':');
        /* This can be zero; POSIX says an empty $PATH component
         * "indicates the current working directory". */
        len = end ? (size_t)(end - start) : strlen(start);
        /* If the component ends in "/", don't insert a slash. */
        len2 = (len == 0 || start[len-1] == '/') ? 0 : 1;
        if (len < PATHSZ &&
            pathf(buffer, "%.*s%.*s%s", (int)len, start, (int)len2, "/", argv0) &&
            access(buffer, accmode) == 0)
            return buffer;

        start = end ? end + 1 : NULL;
    }
    /* Might we have been started as if by execl('sbcl', ...) with a
     * $PATH that does not indicate the cwd? Who knows? (But don't
     * check again if there's a slash; we did that already.) */
    if (!slash && access(argv0, accmode) == 0)
        return pathf(buffer, "%s", argv0);

    return NULL;
}
#endif /* LISP_FEATURE_WIN32 */

static size_t
parse_size_arg(char *arg, char *arg_name)
{
  char *tail;
  size_t power = 20, res;

  res = strtoul(arg, &tail, 0);

  if (arg == tail) {
    lose("%s argument is not a number: %s", arg_name, arg);
  } else if (tail[0]) {
    if (!strcasecmp("KB", tail) || !strcasecmp("KIB", tail)) {
      power = 10;
    } else if (!strcasecmp("MB", tail) || !strcasecmp("MIB", tail)) {
      power = 20;
    } else if (!strcasecmp("GB", tail) || !strcasecmp("GIB", tail)) {
      power = 30;
    } else if (!strcasecmp("TB", tail) || !strcasecmp("TIB", tail)) {
      power = 40;
    } else {
      lose("%s argument has an unknown suffix: %s", arg_name, tail);
    }
  }
  if ((res <= 0) ||
      (res >= (SIZE_MAX >> power))) {
    lose("%s argument is out of range: %s", arg_name, arg);
  }
  res <<= power;
  return res;
}


static void print_environment(int argc, char *argv[], char *envp[])
{
    int n = 0;
    printf("; Commandline arguments:\n");
    while (n < argc) {
        printf(";  %2d: \"%s\"\n", n, argv[n]);
        ++n;
    }
    n = 0;
    printf(";\n; Environment:\n");
    while (envp[n]) {
        printf(";  %2d: \"%s\"\n", n, envp[n]);
        ++n;
    }
}

char *dir_name(char *path) {
    if (path == NULL)
        return NULL;

    char* result;
    char slashchar =
#ifdef LISP_FEATURE_WIN32
        '\\';
#else
    '/';
#endif

    char *slash = strrchr(path, slashchar);

    if (slash) {
        int prefixlen = slash - path + 1; // keep the slash in the prefix
        result = checked_malloc(prefixlen + 1);
        memcpy(result, path, prefixlen);
        result[prefixlen] = 0;
        return result;
    } else {
        return NULL;
    }
}


struct lisp_startup_options lisp_startup_options;

struct cmdline_options {
    char *core;
#ifdef LISP_FEATURE_WIN32
    wchar_t
#else
    char
#endif
     **argv;
    bool disable_lossage_handler_p;
    int merge_core_pages;
};

static int is_memsize_arg(char *argv[], int argi, int argc, int *merge_core_pages)
{
    char *arg = argv[argi];
    if (!strcmp(arg, "--dynamic-space-size")) {
        if ((argi+1) >= argc) lose("missing argument for --dynamic-space-size");
        dynamic_space_size = parse_size_arg(argv[argi+1],
                                            "--dynamic-space-size");
        return 2; // return number of elements of argv[] consumed
    }
    if (!strcmp(arg, "--control-stack-size")) {
        if ((argi+1) >= argc) lose("missing argument for --control-stack-size");
        thread_control_stack_size = parse_size_arg(argv[argi+1], "--control-stack-size");
        return 2;
    }
    if (!strcmp(arg, "--tls-limit")) {
        // this is not named "tls-size" because "size" is not the
        // best measurement for how many symbols to allow
        if ((argi+1) >= argc) lose("missing argument for --tls-limit");
        dynamic_values_bytes = bytes_per_tls_symbol * atoi(argv[argi+1]);
        return 2;
    }
    if (!strcmp(arg, "--merge-core-pages")) {
        *merge_core_pages = 1;
        return 1;
    }
    if (!strcmp(arg, "--no-merge-core-pages")) {
        *merge_core_pages = 0;
        return 1;
    }
    return 0;
}

static struct cmdline_options
parse_argv(struct memsize_options memsize_options,
           int argc, char *argv[], char *envp[], char *core)
{
#ifdef LISP_FEATURE_WIN32
    wchar_t
#else
        char
#endif
        **sbcl_argv = 0;
    /* other command line options */
    bool disable_lossage_handler_p
#if defined(LISP_FEATURE_SB_LDB)
        = 0;
#else
        = 1;
#endif
    bool debug_environment_p = 0;
    int merge_core_pages = -1;

    int argi = 1;
    int n_consumed;
    if (memsize_options.present_in_core) {
        /* Our arg parsing isn't (and can't be) integrated with the application's,
         * but we really want users to be able to override the heap size.
         * So don't parse most options, but _do_ parse memory size options and/or
         * core page merging options, wherever they occur, and strip them out.
         * Any args that remain are passed through to Lisp.
         *
         * This does have a small semantic glitch: If your executable accepts
         * flags such as "--my-opt" "--merge-core-pages" where "--merge-core-pages"
         * is literally (and perversely) the value the user gives to "--my-opt",
         * that's just too bad! The somewhat conventional "--" option will stop
         * parsing SBCL options and pass everything else through including the "--".
         * The rationale for passing "--" through is that we're trying to be
         * as uninvasive as possible. Let's hope that nobody needs to put a "--"
         * to the left of any of the memory size options */
        dynamic_space_size = memsize_options.dynamic_space_size;
        thread_control_stack_size = memsize_options.thread_control_stack_size;
        dynamic_values_bytes = memsize_options.thread_tls_bytes;
        if (memsize_options.present_in_core == 2) {
            int stop_parsing = 0; // have we seen '--'
            int output_index = 1;
#ifndef LISP_FEATURE_WIN32
            sbcl_argv = checked_malloc((argc + 1) * sizeof(char *));
            char **argv_source = argv;
#else
            int wargc;
            wchar_t **argv_source;
            argv_source = CommandLineToArgvW(GetCommandLineW(), &wargc);
            sbcl_argv = checked_malloc((wargc + 1) * sizeof(wchar_t *));
#endif
            sbcl_argv[0] = argv_source[0];

            while (argi < argc) {
                if (stop_parsing) // just copy it over
                    sbcl_argv[output_index++] = argv_source[argi++];
                else if (!strcmp(argv[argi], "--")) // keep it, but parse nothing else
                    sbcl_argv[output_index++] = argv_source[argi++], stop_parsing = 1;
                else if ((n_consumed = is_memsize_arg(argv, argi, argc, &merge_core_pages)))
                    argi += n_consumed; // eat it
                else // default action - copy it
                    sbcl_argv[output_index++] = argv_source[argi++];
            }
            sbcl_argv[output_index] = 0;
        } else {
#ifndef LISP_FEATURE_WIN32
            sbcl_argv = argv;
#else
            int wargc;
            sbcl_argv = CommandLineToArgvW(GetCommandLineW(), &wargc);
#endif
        }
    } else {
        bool end_runtime_options = 0;
        /* Parse our any of the command-line options that we handle from C,
         * stopping at the first one that we don't, and leave the rest */
        while (argi < argc) {
            char *arg = argv[argi];
            if (0 == strcmp(arg, "--script")) {
                /* This is both a runtime and a toplevel option. As a
                 * runtime option, it is equivalent to --noinform.
                 * This exits, and does not increment argi, so that
                 * TOPLEVEL-INIT sees the option. */
                lisp_startup_options.noinform = 1;
                end_runtime_options = 1;
                disable_lossage_handler_p = 1;
                lose_on_corruption_p = 1;
                break;
            } else if (0 == strcmp(arg, "--noinform")) {
                lisp_startup_options.noinform = 1;
                ++argi;
            } else if (0 == strcmp(arg, "--core")) {
                if (core) {
                    lose("more than one core file specified");
                } else {
                    ++argi;
                    if (argi >= argc) {
                        lose("missing filename for --core argument");
                    }
                    core = copied_string(argv[argi]);
                    ++argi;
                }
            } else if (0 == strcmp(arg, "--help")) {
                /* I think this is the (or a) usual convention: upon
                 * seeing "--help" we immediately print our help
                 * string and exit, ignoring everything else. */
                print_help();
                exit(0);
            } else if (0 == strcmp(arg, "--version")) {
                /* As in "--help" case, I think this is expected. */
                print_version();
                exit(0);
            } else if ((n_consumed = is_memsize_arg(argv, argi, argc, &merge_core_pages))) {
                argi += n_consumed;
            } else if (0 == strcmp(arg, "--debug-environment")) {
                debug_environment_p = 1;
                ++argi;
            } else if (0 == strcmp(arg, "--disable-ldb")) {
                disable_lossage_handler_p = 1;
                ++argi;
            } else if (0 == strcmp(arg, "--lose-on-corruption")) {
                lose_on_corruption_p = 1;
                ++argi;
            } else if (0 == strcmp(arg, "--end-runtime-options")) {
                end_runtime_options = 1;
                ++argi;
                break;
            } else {
                /* This option was unrecognized as a runtime option,
                 * so it must be a toplevel option or a user option,
                 * so we must be past the end of the runtime option
                 * section. */
                break;
            }
        }
        /* This is where we strip out those options that we handle. We
         * also take this opportunity to make sure that we don't find
         * an out-of-place "--end-runtime-options" option. */
        {
            char *argi0 = argv[argi];
            int argj = 1;
#ifndef LISP_FEATURE_WIN32
            /* (argc - argi) for the arguments, one for the binary,
               and one for the terminating NULL. */
            sbcl_argv = checked_malloc((2 + argc - argi) * sizeof(char *));
            sbcl_argv[0] = argv[0];
            while (argi < argc) {
                char *arg = argv[argi++];
                /* If we encounter --end-runtime-options for the first
                 * time after the point where we had to give up on
                 * runtime options, then the point where we had to
                 * give up on runtime options must've been a user
                 * error. */
                if (!end_runtime_options &&
                    0 == strcmp(arg, "--end-runtime-options")) {
                    lose("bad runtime option \"%s\"", argi0);
                }
                sbcl_argv[argj++] = arg;
            }
#else
            /* The runtime options are processed as chars above, which may
             * not always work but may be good enough for now, as it
             * has been for a long time. */
            int wargc;
            wchar_t** wargv;
            wargv = CommandLineToArgvW(GetCommandLineW(), &wargc);
            sbcl_argv = checked_malloc((((argi < wargc) ? (wargc - argi) : 0) + 2)
                                          * sizeof(wchar_t *));
            sbcl_argv[0] = wargv[0];
            while (argi < wargc) {
                wchar_t *warg = wargv[argi++];
                if (!end_runtime_options &&
                    0 == wcscmp(warg, L"--end-runtime-options")) {
                    lose("bad runtime option \"%s\"", argi0);
                }
                sbcl_argv[argj++] = warg;
            }
#endif
            sbcl_argv[argj] = 0;
        }
    }
    if (debug_environment_p) {
        print_environment(argc, argv, envp);
    }

    struct cmdline_options o;
    o.core = core;
    o.argv = sbcl_argv;
    o.disable_lossage_handler_p = disable_lossage_handler_p;
    o.merge_core_pages = merge_core_pages;
    return o;
}

/* Configure many globals that can be set from or affected by argv,
 * environ, our runtime file's contents, or other file system
 * state. At present, these are:
 *
 * dynamic_space_size
 * thread_control_stack_size
 * dynamic_values_bytes
 * noinform (techically a struct member, but it's the only member)
 * lossage_handler
 * lose_on_corruption_p
 * sbcl_runtime
 * sbcl_runtime_home
 * posix_argv
 * core_string
 * embedded_core_offset
 * merge_core_pages
 * disable_lossage_handler_p
 */
void
dynamic_init(int argc, char **argv, char **envp)
{
    char *core = 0;

    embedded_core_offset = 0;
    merge_core_pages = -1; /* means "default" */
    disable_lossage_handler_p = 0; /* boolean false */

    struct memsize_options memsize_options;
    memsize_options.present_in_core = 0;

    /* Check early to see if this executable has an embedded core,
     * which also populates memsize_options if the core has runtime
     * options. */
    char *os_pn, *fs_pn = NULL;
    os_vm_offset_t offset;
    if ((os_pn = os_get_runtime_executable_path())) {
        offset = search_for_embedded_core(os_pn, &memsize_options);
        if (offset != -1) {
            core = os_pn;
            embedded_core_offset = offset;
        }
    }

    /* The OS method can return the dynamic linker's pathname if we're
     * invoked by '/lib/ld.so <executable>'. So try one found in $PATH
     * when it's not the same string we got from the OS. */
    if (!core && (fs_pn = search_for_executable(argv[0], NULL))) {
        /* os_pn & fs_pn can be different pathnames for the same file;
         * even if so, we still want to do search_for_embedded_core()
         * again, because maybe we can't open os_pn but can fs_pn. */
        if (!os_pn || strcmp(os_pn, fs_pn)) {
            offset = search_for_embedded_core(fs_pn, &memsize_options);
            if (offset != -1) {
                core = fs_pn;
                embedded_core_offset = offset;
            }
        }
    }
    /* We prefer the result from search_for_executable(), because
     * os_get_runtime_executable_path() has messy edge cases across
     * Unices. But we need to use os_pn on Windows: we don't do
     * search_for_executable() there, and may have fewer reasons to
     * mistrust GetModuleFileNameA(). */
    sbcl_runtime = NULL;
    if (fs_pn) { /* Note: this currently never happens on Windows. */
        sbcl_runtime = fs_pn;
        if (os_pn != core) {
            free(os_pn);
            os_pn = NULL;
        }
    } else {
        sbcl_runtime = os_pn;
    }
    /* fs_pn can be relative. Can os_pn? Who knows? */
    {
        char abspath[PATHSZ];
        if (maybe_absolutize(sbcl_runtime, abspath)) {
            if (os_pn != core) {
                free(os_pn); /* But hold onto fs_pn a little longer */
                os_pn = NULL;
            }
            sbcl_runtime = copied_string(abspath);
        }
    }
    sbcl_runtime_home = NULL;
#ifndef LISP_FEATURE_WIN32
    /* Use argv[0] as a pathname naming the runtime if and only if
     * search_for_executable(argv[0],...) found it to exist. (Or if we
     * found a core in os_pn. This is solely for backward
     * compatibility; it seems fishy to support standalone executables
     * relying on homedir discovery: who's putting standalone
     * executables next to their 'sbcl' binary?) */
    if ((fs_pn && strcmp(fs_pn, argv[0]) == 0) || (os_pn && os_pn == core))
        /* Should we tidy_pathname() a copy of argv[0] first?
         * Movability has historically used argv[0] verbatim here, so
         *
         * $ cd /usr/local/bin
         * $ .////./sbcl --noinform --quit                      \
         *      --eval '(format t "~A~%" sb-sys::*core-string*)'
         * .////./../lib/sbcl/sbcl.core
         *
         * This also affects the defaulted homedir, except that Lisp
         * pathname parsing coalesces consecutive slashes. */
        sbcl_runtime_home = dir_name(argv[0]);
    if (fs_pn != sbcl_runtime && fs_pn != core)
        free(fs_pn);
#else
    /* TODO: figure out whether this is fishy on Windows too. */
    sbcl_runtime_home = dir_name(argv[0]);
#endif /* LISP_FEATURE_WIN32 */
    if (!sbcl_runtime_home)
        sbcl_runtime_home = dir_name(sbcl_runtime);
    if (!sbcl_runtime_home)
        sbcl_runtime_home = libpath;

    /* We ought to pick a style: pass down and/or return structs, or
     * just clobber globals, (parse_argv() does all 3.) */
    struct cmdline_options options = parse_argv(memsize_options, argc, argv, envp, core);
    disable_lossage_handler_p = options.disable_lossage_handler_p;
    merge_core_pages = options.merge_core_pages;

    /* Align down to multiple of page_table page size, and to the appropriate
     * stack alignment. */
    dynamic_space_size &= ~(sword_t)(BACKEND_PAGE_BYTES-1);
#ifdef LISP_FEATURE_GENERATIONAL
    dynamic_space_size &= ~(sword_t)(GENCGC_PAGE_BYTES-1);
#endif
    thread_control_stack_size &= ~(sword_t)(CONTROL_STACK_ALIGNMENT_BYTES-1);

    /* If no core file was specified, look for one. */
    core = options.core;
    if (!core && !(core = search_for_core())) {
      /* Try resolving symlinks */
      if (sbcl_runtime) {
        if (sbcl_runtime_home != libpath)
            free(sbcl_runtime_home);
        char* real = sb_destpath(sbcl_runtime, NULL);
        if (!real)
          goto lose;
        sbcl_runtime_home = dir_name(real);
        free(real);
        if (!sbcl_runtime_home)
          goto lose;
        if(!(core = search_for_core()))
          goto lose;
      } else {
      lose:
        lose("Can't find sbcl.core");
      }
    }

    if (embedded_core_offset)
        lisp_startup_options.noinform = 1;

    if (embedded_core_offset == 0) {
        /* Here we make a last attempt at recognizing an embedded core,
         * so that a file with an embedded core is a valid argument to
         * --core.  We take care that any decisions on special behaviour
         * (suppressed banner, embedded options) have already been made
         * before we reach this block, so that there is no observable
         * difference between "embedded" and "bare" images given to
         * --core. */
        os_vm_offset_t offset = search_for_embedded_core(core, 0);
        if (offset != -1)
            embedded_core_offset = offset;
    }

    /* Pass core filename and the processed argv into Lisp. They'll
     * need to be processed further there, to do locale conversion.
     */
    core_string = core;
    posix_argv = options.argv;
}

void dyndebug_init(void);

int
initialize_lisp(int argc, char *argv[], char *envp[])
{
#ifdef LISP_FEATURE_WIN32
    /* Exception handling support structure. Evil Win32 hack. */
    struct lisp_exception_frame exception_frame;
#endif
#ifdef LISP_FEATURE_UNIX
#ifdef LISP_FEATURE_OS_PROVIDES_CLOCK_GETTIME
    clock_gettime(CLOCK_MONOTONIC, &lisp_init_time);
#else
    struct timeval tv;
    gettimeofday(&tv, NULL);
    lisp_init_time.tv_sec = tv.tv_sec;
    lisp_init_time.tv_nsec = tv.tv_usec * 1000;
#endif
#endif

    extern void sb_query_os_page_size();
    sb_query_os_page_size();

    bool have_hardwired_spaces = os_preinit(argv, envp);

    interrupt_init();
#ifdef LISP_FEATURE_UNIX
    /* Use SETMASK instead of BLOCK to clear the inhereted sigmask. */
    thread_sigmask(SIG_SETMASK, &blockable_sigset, 0);
#endif

    dynamic_init(argc, argv, envp);
    os_init();
    dyndebug_init();
    // FIXME: if the 'have' flag is 0 and you've disabled disabling of ASLR
    // then we haven't done an exec(), nor unmapped the mappings that were obtained
    // already obtained (if any) so it is unhelpful to try again here.
    if (!have_hardwired_spaces) allocate_hardwired_spaces(1);
    gc_init();

    if (!lisp_startup_options.noinform) {
        print_banner();
        fflush(stdout);
    }

    globals_init();

    /* Doing this immediately after the core has been located
     * and before any random malloc() calls occur improves the chance
     * of mapping dynamic space at our preferred address (if movable).
     * If not movable, it was already mapped in allocate_spaces(). */
    /* (How seriously should we worry "random malloc() calls" before
     * we get here? There will have been several in dynamic_init();
     * interrupt_init() can calloc(); gc_init() calloc()s. And any
     * preceding stdio usage might have malloc()ed too.) */
    struct initfunctions initfun
        = load_core_file(core_string, embedded_core_offset, merge_core_pages);
    if (!initfun.lispfun) lose("couldn't find initial function");

#if defined(SVR4) || defined(__linux__) || defined(__NetBSD__) || defined(__HAIKU__)
    tzset();
#endif

    if (!disable_lossage_handler_p)
        enable_lossage_handler();

#ifdef LISP_FEATURE_OS_PROVIDES_DLOPEN
    // Address of undefined_alien is unimportant so leave it until last to allocate
    undefined_alien_address =
        os_alloc_gc_space(0, MOVABLE|IS_GUARD_PAGE, NULL, os_reported_page_size);
    if (!undefined_alien_address) lose("could not allocate guard page for undefined alien");
#endif
    os_link_runtime(initfun.c_linkage_vector, initfun.c_linkage_count);

#ifdef LISP_FEATURE_IMMOBILE_SPACE
    /* Delayed until after dynamic space has been mapped, fixups made,
     * and/or immobile-space linkage entries written,
     * since it was too soon earlier to handle write faults. */
    write_protect_immobile_space();
#endif

    /* Requires STATIC_SPACE_START to have been calculated. */
#if defined(LISP_FEATURE_SB_SAFEPOINT)
    extern void safepoint_init(void);
    safepoint_init();
#endif

    arch_install_interrupt_handlers();
#ifndef LISP_FEATURE_WIN32
    os_install_interrupt_handlers();
# ifdef LISP_FEATURE_SB_SAFEPOINT
    ll_install_handler(SIGURG, thruption_handler);
# elif defined LISP_FEATURE_SB_THREAD
    ll_install_handler(SIG_STOP_FOR_GC, sig_stop_for_gc_handler);
# endif
#else
/*     wos_install_interrupt_handlers(handler); */
    wos_install_interrupt_handlers(&exception_frame);
#endif

    create_main_lisp_thread(initfun.lispfun);
    return 0;
}

int lisp_gc_strategy_id() { return GC_STRATEGY_ID; }

/**
 * Convert UTF-8 to UCS4 assuming adequate output space and well-formed input.
 *  input -  pointer to UTF-8 octets
 *  in_len - number of octets to process
 *  output - VECTOR-SAP of the resulting Lisp SIMPLE-CHARACTER-STRING
 * Returns the number of UCS4 characters placed into 'output'
 */
size_t utf8_into_simple_character_string(const uint8_t* input, size_t in_len, uint32_t* output)
{
    const uint8_t* in = input;
    const uint8_t* end = input + in_len;
    uint32_t* out_start = output;

    while (in < end) {
        uint8_t first = *in++;
        uint32_t c; // codepoint
        if (first < 0x80) { // 1-byte sequence (0xxxxxxx)
            c = first;
        } else if (first < 0xE0) { // 2-byte sequence (110xxxxx 10xxxxxx)
            c = ((first & 0x1F) << 6) | (in[0] & 0x3F);
            in += 1;
        } else if (first < 0xF0) { // 3-byte sequence (1110xxxx 10xxxxxx 10xxxxxx)
            c = ((first & 0x0F) << 12) | ((in[0] & 0x3F) << 6) | (in[1] & 0x3F);
            in += 2;
        } else { // 4-byte sequence (11110xxx 10xxxxxx 10xxxxxx 10xxxxxx)
            c = ((first & 0x07) << 18) | ((in[0] & 0x3F) << 12)
              | ((in[1] & 0x3F) << 6) | (in[2] & 0x3F);
            in += 3;
        }
        *output++ = c;
    }
    return output - out_start;
}
