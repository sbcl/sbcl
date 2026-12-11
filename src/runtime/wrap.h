/*
 * Data structures used in wrap.c.
 */
#ifndef _SBCL_WRAP_H_
#define _SBCL_WRAP_H_

#include <stdint.h>
#include <sys/types.h>
#include <time.h>

/* a representation of stat(2) results which doesn't depend on CPU or OS */
struct stat_wrapper {
    /* KLUDGE: The verbose wrapped_st_ prefixes are to protect us from
     * the C preprocessor as wielded by the fiends of OpenBSD, who do
     * things like
     *    #define st_atime        st_atimespec.tv_sec
     * I remember when I was young and innocent, I read about how the
     * C preprocessor isn't to be used to globally munge random
     * lowercase symbols like this, because things like this could
     * happen, and I nodded sagely. But now I know better.:-| This is
     * another entry for Dan Barlow's ongoing episodic rant about C
     * header files, I guess.. -- WHN 2001-05-10 */
    uintptr_t     wrapped_st_dev;         /* device */
    uint64_t      wrapped_st_ino;         /* inode */
    mode_t        wrapped_st_mode;        /* protection */
    uintptr_t     wrapped_st_nlink;       /* number of hard links */
    uintptr_t     wrapped_st_uid;         /* user ID of owner */
    uintptr_t     wrapped_st_gid;         /* group ID of owner */
    uintptr_t     wrapped_st_rdev;        /* device type (if inode device) */
    int64_t       wrapped_st_size;        /* total size, in bytes */
    uintptr_t     wrapped_st_blksize;     /* blocksize for filesystem I/O */
    uintptr_t     wrapped_st_blocks;      /* number of blocks allocated */
    time_t        wrapped_st_atime;       /* time_t of last access */
    time_t        wrapped_st_mtime;       /* time_t of last modification */
    time_t        wrapped_st_ctime;       /* time_t of last change */
};

#endif /* _SBCL_WRAP_H_ */
