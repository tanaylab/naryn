#ifndef EMR_H_INCLUDED
#define EMR_H_INCLUDED

#include <sys/stat.h>
#include <sys/time.h>
#include <utility>
#include <cstdint>


#ifdef PYTHON

    #define unif_rand drand48

    void vmsg(const char *fmt, ...);
    void vemsg(const char *fmt, ...);

#else

    #ifndef R_NO_REMAP
#  define R_NO_REMAP
#endif
#include <R.h>
    #include <Rinternals.h>

    #ifdef length
    #undef length
    #endif

    #ifdef error
    #undef error
    #endif

    #define vmsg Rprintf
    #define vemsg REprintf

#endif

inline bool operator==(const struct timespec &t1, const struct timespec &t2) { return t1.tv_sec == t2.tv_sec && t1.tv_nsec == t2.tv_nsec; }
inline bool operator!=(const struct timespec &t1, const struct timespec &t2) { return !(t1 == t2); }
inline bool operator<(const struct timespec &t1, const struct timespec &t2) { return t1.tv_sec < t2.tv_sec || (t1.tv_sec == t2.tv_sec && t1.tv_nsec < t2.tv_nsec); }
inline bool operator>(const struct timespec &t1, const struct timespec &t2) { return t2 < t1; }
inline bool operator<=(const struct timespec &t1, const struct timespec &t2) { return !(t2 < t1); }
inline bool operator>=(const struct timespec &t1, const struct timespec &t2) { return !(t1 < t2); }

#if defined(__APPLE__)
inline struct timespec get_file_mtime(struct stat &st) { return st.st_mtimespec; }
#else
inline struct timespec get_file_mtime(struct stat &st){ return st.st_mtim; }
#endif

// Tells whether a file is the one that was read. Its time alone does not: two writes may be closer than
// the resolution of the clock of the file system. Every write replaces the file, so its inode changes.
struct FileStamp {
    struct timespec mtime{0, 0};
    off_t           size{0};
    ino_t           ino{0};

    FileStamp() {}
    FileStamp(struct stat &st) : mtime(get_file_mtime(st)), size(st.st_size), ino(st.st_ino) {}

    bool operator==(const FileStamp &o) const { return mtime == o.mtime && size == o.size && ino == o.ino; }
    bool operator!=(const FileStamp &o) const { return !(*this == o); }
};

#endif

