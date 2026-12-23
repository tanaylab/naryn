#include <cmath>
#include <memory>

#include "naryn.h"
#include "EMRDb.h"
#include "EMRLogicalTrack.h"
#include "EMRPoint.h"
#include "EMRTrack.h"

#ifndef R_NO_REMAP
#  define R_NO_REMAP
#endif
#include <R.h>
#include <Rinternals.h>

#ifdef length
#undef length
#endif

struct LogicalTrackInfo {
    set<double> unique_vals;
	double minval;
	double maxval;
    unsigned minid;
    unsigned maxid;    
    unsigned mintime;
    unsigned maxtime;
    double num_vals;

    void update_id_time_info(EMRPoint v) {
        minid = min(minid, v.id);
        maxid = max(maxid, v.id);
        mintime = min(mintime, v.timestamp.hour());
        maxtime = max(maxtime, v.timestamp.hour());
    }

    void update_val_info(double v) {
        if (!std::isnan(v))
            unique_vals.insert(v);
        num_vals++;
        minval = min(minval, v);
	    maxval = max(maxval, v);
    }

	LogicalTrackInfo() :        
	 	minval(numeric_limits<double>::max()),
	 	maxval(-numeric_limits<double>::max()),
     	minid(numeric_limits<unsigned>::max()),
     	maxid(0),
     	mintime(numeric_limits<unsigned>::max()),
     	maxtime(0),
        num_vals(0) {}
};

// Replaces g_db with a clean EMRDb instance, in order to ignore the current ids subset, until the end of the scope
class CleanDb {
public:
    CleanDb(const vector<string> &dbdirs, const vector<bool> &load_on_demand) : m_db(new EMRDb), m_orig_db(g_db) {
        m_db->init(dbdirs, load_on_demand, false);
        g_db = m_db.get();
    }

    ~CleanDb() { g_db = m_orig_db; }

private:
    unique_ptr<EMRDb> m_db;
    EMRDb            *m_orig_db;
};


extern "C" {

SEXP emr_logical_track_user_info(SEXP _track, SEXP _source, SEXP _dbdirs, SEXP _envir)

{
	try {
        Naryn naryn(_envir);
        
        enum { PATH, TYPE, DATA_TYPE, CATEGORICAL, NUM_VALS, NUM_UNIQUE_VALS, MIN_VAL, MAX_VAL, MIN_ID, MAX_ID, MIN_TIME, MAX_TIME, NUM_COLS };
        const char *COL_NAMES[NUM_COLS] = { "path", "type", "data.type", "categorical", "num.vals", "num.unique.vals", "min.val", "max.val", "min.id", "max.id", "min.time", "max.time" };

        vector<string> dbdirs; 
        vector<bool> load_on_demand; 

        if (!Rf_isNull(_dbdirs)) {
            for (int i = 0; i < Rf_length(_dbdirs); i++){
                dbdirs.push_back(CHAR(STRING_ELT(_dbdirs, i)));
            }
        }

        for (int i = 0; i < Rf_length(_dbdirs); i++){
                load_on_demand.push_back(true);
        }

        const char *logical_trackname = CHAR(STRING_ELT(_track, 0));
        string path = g_db->logical_track_filename(string(logical_trackname));
        const EMRLogicalTrack *logical_track = g_db->logical_track(logical_trackname);
        if (!logical_track)
            verror("Logical track %s does not exist", logical_trackname);
        const unordered_set<double> vals(logical_track->values.begin(), logical_track->values.end());
        CleanDb clean_db(dbdirs, load_on_demand);

        LogicalTrackInfo summary;
        const char *trackname = CHAR(STRING_ELT(_source, 0));
        EMRTrack *track = g_db->track(trackname);
        if (!track)
            verror("Source track %s of logical track %s does not exist", trackname, logical_trackname);

        // Not a scan of a track expression: at a record without a reference its value is that of all the
        // records of the hour.
        EMRTrack::Iterator itr(track, 0, (unsigned)-1, unordered_set<double>(vals));
        for (itr.begin(); !itr.isend(); itr.next()) {
            check_interrupt();
            summary.update_id_time_info(itr.point());
            summary.update_val_info(itr.val());
        }

		SEXP answer;
        SEXP names, rtype, rdata_type, rcategorical, rnum_vals, rmin_id, rmax_id, rmin_time, rmax_time,  rmin_val, rmax_val, rnum_unique_vals, rpath;

		rprotect(answer = RSaneAllocVector(VECSXP, NUM_COLS));
        rprotect(names = RSaneAllocVector(STRSXP, NUM_COLS));
        rprotect(rpath = RSaneAllocVector(STRSXP, 1));
        rprotect(rtype = RSaneAllocVector(STRSXP, 1));
        rprotect(rdata_type = RSaneAllocVector(STRSXP, 1));
        rprotect(rcategorical = RSaneAllocVector(LGLSXP, 1));
        rprotect(rnum_vals = RSaneAllocVector(INTSXP, 1));
        rprotect(rnum_unique_vals = RSaneAllocVector(INTSXP, 1));
        rprotect(rmin_val = RSaneAllocVector(REALSXP, 1));
        rprotect(rmax_val = RSaneAllocVector(REALSXP, 1));
        rprotect(rmin_id = RSaneAllocVector(INTSXP, 1));
        rprotect(rmax_id = RSaneAllocVector(INTSXP, 1));
        rprotect(rmin_time = RSaneAllocVector(INTSXP, 1));
        rprotect(rmax_time = RSaneAllocVector(INTSXP, 1));

        SET_STRING_ELT(rpath, 0, Rf_mkChar(path.c_str()));
        SET_STRING_ELT(rtype, 0, Rf_mkChar(EMRTrack::TRACK_TYPE_NAMES[track->track_type()]));
        SET_STRING_ELT(rdata_type, 0, Rf_mkChar(EMRTrack::DATA_TYPE_NAMES[track->data_type()]));
        LOGICAL(rcategorical)[0] = track->is_categorical();
        INTEGER(rnum_vals)[0] = summary.num_vals;
        INTEGER(rnum_unique_vals)[0] = summary.unique_vals.size();
        REAL(rmin_val)[0] = summary.num_vals ? summary.minval : numeric_limits<double>::quiet_NaN();
        REAL(rmax_val)[0] = summary.num_vals ? summary.maxval : numeric_limits<double>::quiet_NaN();
        INTEGER(rmin_id)[0] = summary.num_vals ? summary.minid : NA_INTEGER;
        INTEGER(rmax_id)[0] = summary.num_vals ? summary.maxid : NA_INTEGER;
        INTEGER(rmin_time)[0] = summary.num_vals ? summary.mintime : NA_INTEGER;
        INTEGER(rmax_time)[0] = summary.num_vals ? summary.maxtime : NA_INTEGER;

        for (int i = 0; i < NUM_COLS; i++)
            SET_STRING_ELT(names, i, Rf_mkChar(COL_NAMES[i]));

		SET_VECTOR_ELT(answer, CATEGORICAL, rcategorical);        
        SET_VECTOR_ELT(answer, PATH, rpath);
        SET_VECTOR_ELT(answer, TYPE, rtype);
        SET_VECTOR_ELT(answer, DATA_TYPE, rdata_type);
        SET_VECTOR_ELT(answer, NUM_VALS, rnum_vals);
        SET_VECTOR_ELT(answer, NUM_UNIQUE_VALS, rnum_unique_vals);
        SET_VECTOR_ELT(answer, MIN_VAL, rmin_val);
        SET_VECTOR_ELT(answer, MAX_VAL, rmax_val);
        SET_VECTOR_ELT(answer, MIN_ID, rmin_id);
        SET_VECTOR_ELT(answer, MAX_ID, rmax_id);
        SET_VECTOR_ELT(answer, MIN_TIME, rmin_time);
        SET_VECTOR_ELT(answer, MAX_TIME, rmax_time);

        Rf_setAttrib(answer, R_NamesSymbol, names);

        rreturn(answer);
    } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }
	rreturn(R_NilValue);
}

}

