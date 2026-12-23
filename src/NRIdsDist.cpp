#include <algorithm>

#include "EMRLogicalTrack.h"
#include "EMRProgressReporter.h"
#include "EMRTrack.h"
#include "naryn.h"
#include "NRPoint.h"
#include "NRTrackExpressionScanner.h"

extern "C" {

SEXP emr_ids_dist(SEXP _ids, SEXP _tracks, SEXP _envir)
{
	try {
        Naryn naryn(_envir);

        if (!Rf_isString(_tracks) || Rf_length(_tracks) < 1)
            verror("'tracks' argument must be a vector of strings");

        vector<unsigned> ids;
        vector<EMRTrack *> tracks;
        vector<unsigned> res;
        EMRProgressReporter progress;

        if (Rf_isString(_ids) && Rf_length(_ids) == 1) { // it's a track name
            const char *trackname = CHAR(STRING_ELT(_ids, 0));
            EMRTrack *track = g_db->track(trackname);
            if (!track)
                verror("Track %s does not exist", trackname);
            track->ids(ids);
        } else {  // IDs or Id-Time table
            NRPoint::convert_rids(_ids, &ids);
            sort(ids.begin(), ids.end());
        }

        ids.erase(unique(ids.begin(), ids.end()), ids.end());

        for (int i = 0; i < Rf_length(_tracks); ++i) {
            const char *trackname = CHAR(STRING_ELT(_tracks, i));
            EMRTrack *track = g_db->track(trackname);
            if (!track)
                verror("Track %s does not exist", trackname);
            tracks.push_back(track);
        }

        progress.init(tracks.size(), 1);
        for (vector<EMRTrack *>::const_iterator itrack = tracks.begin(); itrack != tracks.end(); ++itrack) {
            res.push_back((*itrack)->count_ids(ids));
            progress.report(1);
            check_interrupt();
        }
        progress.report_last();

        // pack the answer
        SEXP answer;

        rprotect(answer = RSaneAllocVector(INTSXP, res.size()));

        for (vector<unsigned>::const_iterator ires = res.begin(); ires != res.end(); ++ires)
            INTEGER(answer)[ires - res.begin()] = *ires;

        Rf_setAttrib(answer, R_NamesSymbol, _tracks);

        rreturn(answer);
	} catch (TGLException &e) {
		rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }
	rreturn(R_NilValue);
}

SEXP emr_ids_dist_with_iterator(SEXP _ids, SEXP _tracks, SEXP _stime, SEXP _etime, SEXP _filter, SEXP _envir)
{
	try {
        Naryn naryn(_envir);

        if (!Rf_isString(_tracks) || Rf_length(_tracks) < 1)
            verror("'tracks' argument must be a vector of strings");

        vector<unsigned> ids;
        vector<unsigned> res;
        SEXP riterator;
        EMRProgressReporter progress;

        if (Rf_isString(_ids) && Rf_length(_ids) == 1) { // it's a track name
            const char *trackname = CHAR(STRING_ELT(_ids, 0));
            EMRTrack *track = g_db->track(trackname);
            if (!track)
                verror("Track %s does not exist", trackname);
            track->ids(ids);
        } else {  // IDs or Id-Time table
            NRPoint::convert_rids(_ids, &ids);
            sort(ids.begin(), ids.end());
        }

        ids.erase(unique(ids.begin(), ids.end()), ids.end());

        for (int i = 0; i < Rf_length(_tracks); ++i) {
            const char *trackname = CHAR(STRING_ELT(_tracks, i));
            if (!g_db->track(trackname) && !g_db->logical_track(trackname))
                verror("Track %s does not exist", trackname);
        }

        rprotect(riterator = RSaneAllocVector(STRSXP, 1));

        progress.init(Rf_length(_tracks), 1);
        for (int i = 0; i < Rf_length(_tracks); ++i) {
            unordered_set<unsigned> used_ids;
            NRTrackExprScanner scanner;

            SET_STRING_ELT(riterator, 0, STRING_ELT(_tracks, i));
            scanner.report_progress(false);
            for (scanner.begin(riterator, NRTrackExprScanner::REAL_T, _stime, _etime, riterator, Rf_ScalarLogical(true), _filter); !scanner.isend(); scanner.next())
                used_ids.insert(scanner.point().id);

            res.push_back(used_ids.size());
            progress.report(1);
            check_interrupt();
        }
        progress.report_last();

        // pack the answer
        SEXP answer;

        rprotect(answer = RSaneAllocVector(INTSXP, res.size()));

        for (vector<unsigned>::const_iterator ires = res.begin(); ires != res.end(); ++ires)
            INTEGER(answer)[ires - res.begin()] = *ires;

        Rf_setAttrib(answer, R_NamesSymbol, _tracks);

        rreturn(answer);
	} catch (TGLException &e) {
		rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }
	rreturn(R_NilValue);
}

SEXP emr_ids_vals_dist(SEXP _ids, SEXP _tracks, SEXP _stime, SEXP _etime, SEXP _filter, SEXP _envir)
{
    typedef unordered_map<int64_t, unsigned> Val2Count;

    struct ValCount {
        double val;
        uint64_t count;

        ValCount(double _val, uint64_t _count) : val(_val), count(_count) {}
        bool operator<(const ValCount &o) const { return val < o.val; }
    };

	try {
        Naryn naryn(_envir);

        if (!Rf_isString(_tracks) || Rf_length(_tracks) < 1)
            verror("'tracks' argument must be a vector of strings");

        unordered_set<unsigned> ids;
        vector<unsigned> ids_vec;
        vector<EMRTrack *> tracks;
        vector<Val2Count> res;
        EMRProgressReporter progress;
        SEXP riterator;
        uint64_t tot_num_vals = 0;

        if (Rf_isString(_ids) && Rf_length(_ids) == 1) { // it's a track name
            const char *trackname = CHAR(STRING_ELT(_ids, 0));
            EMRTrack *track = g_db->track(trackname);

            if (!track)
                verror("Track %s does not exist", trackname);

            track->ids(ids_vec);
        } else  // IDs or Id-Time table
            NRPoint::convert_rids(_ids, &ids_vec);

        for (vector<unsigned>::const_iterator iid = ids_vec.begin(); iid != ids_vec.end(); ++iid)
            ids.insert(*iid);

        for (int i = 0; i < Rf_length(_tracks); ++i) {
            const char *trackname = CHAR(STRING_ELT(_tracks, i));
            const EMRLogicalTrack *logical_track = g_db->logical_track(trackname);
            EMRTrack *track = g_db->track(logical_track ? logical_track->source.c_str() : trackname);

            if (!track)
                verror("Track %s does not exist", trackname);

            if (!track->is_categorical())
                verror("Track %s is not categorical", trackname);

            tracks.push_back(track);
        }

        res.resize(Rf_length(_tracks));

        rprotect(riterator = RSaneAllocVector(STRSXP, 1));

        progress.init(tracks.size(), 1);
        for (vector<EMRTrack *>::const_iterator itrack = tracks.begin(); itrack != tracks.end(); ++itrack) {
            NRTrackExprScanner scanner;
            Val2Count &val2count = res[itrack - tracks.begin()];
            vector<double> unique_vals;
            unordered_set<pair<uint64_t, uint64_t>> idval;

            (*itrack)->unique_vals(unique_vals);

            const EMRLogicalTrack *logical_track = g_db->logical_track(CHAR(STRING_ELT(_tracks, itrack - tracks.begin())));
            if (logical_track && logical_track->has_values()) {
                const unordered_set<double> vals(logical_track->values.begin(), logical_track->values.end());
                unique_vals.erase(remove_if(unique_vals.begin(), unique_vals.end(), [&vals](double val) { return !vals.count(val); }), unique_vals.end());
            }
            tot_num_vals += unique_vals.size();

            for (vector<double>::const_iterator ival = unique_vals.begin(); ival != unique_vals.end(); ++ival)
                val2count[*(int64_t *)&*ival] = 0;

            SET_STRING_ELT(riterator, 0, STRING_ELT(_tracks, itrack - tracks.begin()));

            scanner.report_progress(false);
            for (scanner.begin(riterator, NRTrackExprScanner::REAL_T, _stime, _etime, riterator, Rf_ScalarLogical(true), _filter); !scanner.isend(); scanner.next()) {
                double val = scanner.real();
                uint64_t val_size_t;                
                memcpy(&val_size_t, &val, sizeof(val));
                if (!std::isnan(val) && val != -1 && ids.find(scanner.point().id) != ids.end() &&
                    idval.find(pair<uint64_t, uint64_t>(val_size_t, (uint64_t)scanner.point().id)) == idval.end())
                {
                    int64_t val_int64_t;
                    memcpy(&val_int64_t, &val, sizeof(val));
                    ++val2count[val_int64_t];
                    idval.insert(pair<uint64_t, uint64_t>(val_size_t, (uint64_t)scanner.point().id));
                }
            }
            progress.report(1);
            check_interrupt();
        }
        progress.report_last();

        // pack the answer
        enum { TRACK, VAL, COUNT, NUM_COLS };

        const char *COL_NAMES[NUM_COLS] = { "track", "val", "count" };

        SEXP answer;
        SEXP rtracks, rtracks_idx, rvals, rcounts;
        SEXP row_names;
        SEXP col_names;

        rprotect(answer = RSaneAllocVector(VECSXP, NUM_COLS));
        rprotect(rtracks_idx = RSaneAllocVector(INTSXP, tot_num_vals));
        rprotect(rvals = RSaneAllocVector(REALSXP, tot_num_vals));
        rprotect(rcounts = RSaneAllocVector(INTSXP, tot_num_vals));
        rprotect(rtracks = RSaneAllocVector(STRSXP, tracks.size()));
        rprotect(col_names = RSaneAllocVector(STRSXP, NUM_COLS));
        rprotect(row_names = RSaneAllocVector(INTSXP, tot_num_vals));

        for (vector<EMRTrack *>::const_iterator itrack = tracks.begin(); itrack != tracks.end(); ++itrack)
            SET_STRING_ELT(rtracks, itrack - tracks.begin(), STRING_ELT(_tracks, itrack - tracks.begin()));

        for (int i = 0; i < NUM_COLS; i++)
            SET_STRING_ELT(col_names, i, Rf_mkChar(COL_NAMES[i]));

        uint64_t idx = 0;
        vector<ValCount> valcounts;

        for (vector<Val2Count>::const_iterator ires = res.begin(); ires != res.end(); ++ires) {
            const Val2Count &val2count = *ires;

            valcounts.clear();
            for (Val2Count::const_iterator ival2count = val2count.begin(); ival2count != val2count.end(); ++ival2count){
                double vc;
                memcpy(&vc, &ival2count->first, sizeof(ival2count->first));                
                valcounts.push_back(ValCount(vc, ival2count->second));
            }

            sort(valcounts.begin(), valcounts.end());

            for (vector<ValCount>::const_iterator ivalcount = valcounts.begin(); ivalcount != valcounts.end(); ++ivalcount) {
                INTEGER(rtracks_idx)[idx] = ires - res.begin() + 1;
                REAL(rvals)[idx] = ivalcount->val;
                INTEGER(rcounts)[idx] = ivalcount->count;
                INTEGER(row_names)[idx] = idx + 1;
                ++idx;
            }
        }

        SET_VECTOR_ELT(answer, TRACK, rtracks_idx);
        SET_VECTOR_ELT(answer, VAL, rvals);
        SET_VECTOR_ELT(answer, COUNT, rcounts);

        Rf_setAttrib(rtracks_idx, R_LevelsSymbol, rtracks);
        Rf_setAttrib(rtracks_idx, R_ClassSymbol, Rf_mkString("factor"));
        Rf_setAttrib(answer, R_NamesSymbol, col_names);
        Rf_setAttrib(answer, R_ClassSymbol, Rf_mkString("data.frame"));
        Rf_setAttrib(answer, R_RowNamesSymbol, row_names);

        rreturn(answer);
	} catch (TGLException &e) {
		rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }
	rreturn(R_NilValue);
}

}

