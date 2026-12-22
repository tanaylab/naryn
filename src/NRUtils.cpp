#include <fcntl.h>
#include <limits.h>
#include <signal.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#include "naryn.h"
#include "NRPoint.h"

using namespace std;

extern "C" {

SEXP C_emr_annotate(SEXP _x, SEXP _y, SEXP _envir)
{
	try {
		Naryn naryn(_envir);

        vector<EMRPoint> xpoints;
        vector<EMRPoint> ypoints;
        vector<pair<uint64_t, uint64_t>> x2y;   // maps a row from x to a row from y

        NRPoint::convert_rpoints(_x, &xpoints, "x: ");
        NRPoint::convert_rpoints(_y, &ypoints, "y: ");

        for (auto ipoint = xpoints.begin() + 1; ipoint < xpoints.end(); ++ipoint) {
            if (*ipoint < *(ipoint - 1))
                verror("\"x\" is not sorted");
        }

        for (auto ipoint = ypoints.begin() + 1; ipoint < ypoints.end(); ++ipoint) {
            if (*ipoint < *(ipoint - 1))
                verror("\"y\" is not sorted");
        }

        // count the number of matches
        auto ix = xpoints.begin();
        auto iy = ypoints.begin();

        while (ix < xpoints.end() && iy < ypoints.end()) {
            while (ix < xpoints.end() && *ix < *iy && !ix->match(*iy)) {
                if (x2y.empty() || (unsigned)x2y.back().first != ix - xpoints.begin())
                    x2y.push_back({ix - xpoints.begin(), -1});     // no match for x: x -> -1
                ++ix;
            }

            if (ix >= xpoints.end())
                break;

            while (iy < ypoints.end() && *iy < *ix && !ix->match(*iy))
                ++iy;

            if (iy >= ypoints.end())
                break;

            if (ix->match(*iy)) {
                x2y.push_back({ix - xpoints.begin(), iy - ypoints.begin()});   // there is match: x -> y

                if (ix->timestamp.refcount() == EMRTimeStamp::NA_REFCOUNT && iy->timestamp.refcount() == EMRTimeStamp::NA_REFCOUNT) {
                    ++ix;
                    ++iy;
                } else {
                    if (ix->timestamp.refcount() != EMRTimeStamp::NA_REFCOUNT)
                        ++ix;
                    if (iy->timestamp.refcount() != EMRTimeStamp::NA_REFCOUNT)
                        ++iy;
                }
            }
        }

        while (ix < xpoints.end()) {
            x2y.push_back({ix - xpoints.begin(), -1});     // no match for x: x -> -1
            ++ix;
        }

        // pack the answer
        SEXP ranswer, rcolnames, rrownames;
        unsigned ymeta_col_offset = NRPoint::REF;

        {
            SEXP rcolnames = Rf_getAttrib(_y, R_NamesSymbol);
            if (Rf_xlength(rcolnames) >= NRPoint::REF && !strcmp(CHAR(STRING_ELT(rcolnames, NRPoint::REF)), NRPoint::COL_NAMES[NRPoint::REF])) // is reference column present in y?
                ++ymeta_col_offset;
        }

        uint64_t num_cols = Rf_xlength(_x) + Rf_xlength(_y) - ymeta_col_offset;
        vector<SEXP> rsrc_cols(num_cols);
        vector<SEXP> rtgt_cols(num_cols);

        rprotect(ranswer = RSaneAllocVector(VECSXP, num_cols));

        Rf_copyMostAttrib(_y, ranswer);
        Rf_copyMostAttrib(_x, ranswer);

        rprotect(rcolnames = RSaneAllocVector(STRSXP, num_cols));
        rprotect(rrownames = RSaneAllocVector(INTSXP, x2y.size()));

        for (uint64_t i = 0; i < (uint64_t)Rf_xlength(_x); ++i) {
            rsrc_cols[i] = VECTOR_ELT(_x, i);
            rprotect(rtgt_cols[i] = RSaneAllocVector(TYPEOF(rsrc_cols[i]), x2y.size()));
            Rf_copyMostAttrib(VECTOR_ELT(_x, i), rtgt_cols[i]);
            SET_STRING_ELT(rcolnames, i, STRING_ELT(Rf_getAttrib(_x, R_NamesSymbol), i));
        }

        for (uint64_t i = ymeta_col_offset; i < (uint64_t)Rf_xlength(_y); ++i) {
            uint64_t idx = Rf_xlength(_x) + i - ymeta_col_offset;
            rsrc_cols[idx] = VECTOR_ELT(_y, i);
            rprotect(rtgt_cols[idx] = RSaneAllocVector(TYPEOF(rsrc_cols[idx]), x2y.size()));
            Rf_copyMostAttrib(VECTOR_ELT(_y, i), rtgt_cols[idx]);
            SET_STRING_ELT(rcolnames, idx, STRING_ELT(Rf_getAttrib(_y, R_NamesSymbol), i));
        }

        for (uint64_t i = 0; i < num_cols; ++i) {
            bool from_x = i < (uint64_t)Rf_xlength(_x);

            if (Rf_isInteger(rsrc_cols[i]) || Rf_isFactor(rsrc_cols[i])) {
                int *src_vals = INTEGER(rsrc_cols[i]);
                int *tgt_vals = INTEGER(rtgt_cols[i]);
                for (auto ix2y = x2y.begin(); ix2y < x2y.end(); ++ix2y) {
                    int idx = from_x ? ix2y->first : ix2y->second;
                    tgt_vals[ix2y - x2y.begin()] = idx == -1 ? NA_INTEGER : src_vals[idx];
                }
            } else if (Rf_isReal(rsrc_cols[i])) {
                double *src_vals = REAL(rsrc_cols[i]);
                double *tgt_vals = REAL(rtgt_cols[i]);
                for (auto ix2y = x2y.begin(); ix2y < x2y.end(); ++ix2y) {
                    int idx = from_x ? ix2y->first : ix2y->second;
                    tgt_vals[ix2y - x2y.begin()] = idx == -1 ? NA_REAL : src_vals[idx];
                }
            } else if (Rf_isLogical(rsrc_cols[i])) {
                int *src_vals = LOGICAL(rsrc_cols[i]);
                int *tgt_vals = LOGICAL(rtgt_cols[i]);
                for (auto ix2y = x2y.begin(); ix2y < x2y.end(); ++ix2y) {
                    int idx = from_x ? ix2y->first : ix2y->second;
                    tgt_vals[ix2y - x2y.begin()] = idx == -1 ? NA_LOGICAL : src_vals[idx];
                }
            } else if (Rf_isString(rsrc_cols[i])) {
                for (auto ix2y = x2y.begin(); ix2y < x2y.end(); ++ix2y) {
                    int idx = from_x ? ix2y->first : ix2y->second;
                    SET_STRING_ELT(rtgt_cols[i], ix2y - x2y.begin(), idx == -1 ? NA_STRING : STRING_ELT(rsrc_cols[i], idx));
                }
            } else
                verror("Unsupported column type \"%s\" found in a data frame of %s", Rf_type2char(TYPEOF(rsrc_cols[i])), from_x ? "x" : "y");
        }

        for (uint64_t i = 0; i < x2y.size(); ++i)
            INTEGER(rrownames)[i] = i + 1;

        for (uint64_t i = 0; i < (uint64_t)Rf_xlength(_x); ++i)
            SET_VECTOR_ELT(ranswer, i, rtgt_cols[i]);

        for (uint64_t i = ymeta_col_offset; i < (uint64_t)Rf_xlength(_y); ++i) {
            uint64_t idx = Rf_xlength(_x) + i - ymeta_col_offset;
            SET_VECTOR_ELT(ranswer, idx, rtgt_cols[idx]);
        }

        Rf_setAttrib(ranswer, R_NamesSymbol, rcolnames);
        Rf_setAttrib(ranswer, R_RowNamesSymbol, rrownames);

        rreturn(ranswer);
	} catch (TGLException &e) {
		rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }
	rreturn(R_NilValue);
}

// Takes the writer lock of a file that is read and written by R code (entries.yaml): the same fcntl
// lock on "<file>.lock" as EMRDb::acquire_writer_lock. Returns the descriptor to pass to
// emr_unlock_file. Not a Naryn session, which would close the descriptor when it ends.
SEXP emr_lock_file(SEXP _filename)
{
    char path[PATH_MAX];
    snprintf(path, sizeof(path), "%s.lock", CHAR(Rf_asChar(_filename)));

    struct flock fl;
    memset(&fl, 0, sizeof(fl));
    fl.l_type = F_WRLCK;

    while (1) {
        // group-writable whatever the umask of the session is, as the rest of the files of the db
        mode_t old_umask = umask(07);
        int fd = open(path, O_RDWR | O_CREAT | O_CLOEXEC, 0666);
        int err = errno;
        umask(old_umask);

        if (fd == -1)
            Rf_error("Failed to open lock file %s: %s", path, strerror(err));

        // the SIGINT handler of R without SA_RESTART, for Ctrl-C to end the wait
        struct sigaction old_act, new_act;
        sigaction(SIGINT, NULL, &old_act);
        new_act = old_act;
        new_act.sa_flags &= ~SA_RESTART;
        sigaction(SIGINT, &new_act, NULL);
        int retv = fcntl(fd, F_SETLKW, &fl);
        err = errno;
        sigaction(SIGINT, &old_act, NULL);

        if (retv != -1)
            return Rf_ScalarInteger(fd);

        close(fd);
        if (err != EINTR)
            Rf_error("Failed to lock %s: %s", path, strerror(err));
        R_CheckUserInterrupt();
    }
}

SEXP emr_unlock_file(SEXP _fd)
{
    close(Rf_asInteger(_fd)); // releases the lock
    return R_NilValue;
}

// Renames a file over another one, whose permissions and group are kept
SEXP emr_replace_file(SEXP _src, SEXP _tgt)
{
    const char *src = CHAR(Rf_asChar(_src));
    const char *tgt = CHAR(Rf_asChar(_tgt));
    struct stat fs;

    if (!stat(tgt, &fs)) {
        if (chown(src, -1, fs.st_gid)) {
            // the user is not in that group: the file stays in the user's own
        }
        chmod(src, fs.st_mode & 07777);
    }
    if (rename(src, tgt))
        Rf_error("Failed to replace file %s: %s", tgt, strerror(errno));
    return R_NilValue;
}

}

