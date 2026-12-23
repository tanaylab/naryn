#include <stdlib.h>
#include <unistd.h>

#include <algorithm>

#include "EMRDb.h"
#include "EMRLogicalTrack.h"
#include "EMRTrack.h"
#include "FileUtils.h"
#include "NRTrackExpressionVars.h"
#include "naryn.h"
#include "strutil.h"

extern "C" {

// Creates logical tracks. _values is a list: the values of each of the tracks, or NULL
SEXP emr_create_logical(SEXP _track, SEXP _src, SEXP _values, SEXP _envir) {
    try {
        Naryn naryn(_envir);

        if (!Rf_isString(_track))
            verror("'track' argument must be a string");
        if (!Rf_isString(_src) || Rf_length(_src) != Rf_length(_track))
            verror("'src' argument must be a string");
        if (TYPEOF(_values) != VECSXP || Rf_length(_values) != Rf_length(_track))
            verror("'values' argument must be a list");

        vector<pair<string, EMRLogicalTrack>> tracks;

        for (int i = 0; i < Rf_length(_track); ++i) {
            SEXP rvalues = VECTOR_ELT(_values, i);
            int num_values = Rf_length(rvalues);
            vector<int> values(num_values);

            if (Rf_isReal(rvalues))
                values.assign(REAL(rvalues), REAL(rvalues) + num_values);
            else if (Rf_isInteger(rvalues))
                values.assign(INTEGER(rvalues), INTEGER(rvalues) + num_values);
            else if (!Rf_isNull(rvalues))
                verror("invalid values parameter (it is not numeric)");

            tracks.emplace_back(CHAR(STRING_ELT(_track, i)), EMRLogicalTrack(CHAR(STRING_ELT(_src, i)), values));
        }

        g_db->create_logical_tracks(tracks);
    } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }

    rreturn(R_NilValue);
}


SEXP update_logical_tracks_file(SEXP _tracks, SEXP _envir) {
    try {
        Naryn naryn(_envir, false);

        if (!g_db)
            verror("Database was not loaded. Please call emr_db.connect.");

        if (!Rf_isString(_tracks))
            verror("'track' argument must be a character vector");

        vector<string> tracks;
        for (int i = 0; i < Rf_length(_tracks); ++i)
            tracks.push_back(CHAR(STRING_ELT(_tracks, i)));

        g_db->update_logical_tracks_file(tracks);
    } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }

    rreturn(R_NilValue);
}

SEXP emr_remove_logical(SEXP _track, SEXP _update, SEXP _rm_vars, SEXP _envir) {
    try {
        Naryn naryn(_envir, Rf_asLogical(_update));

        if (!g_db)
            verror("Database was not loaded. Please call emr_db.connect.");

        if (!Rf_isString(_track) || Rf_length(_track) != 1)
            verror("'track' argument must be a string");

        string trackname = {CHAR(Rf_asChar(_track))};

        if (!g_db->logical_track(trackname)) {
            if (g_db->track(trackname)) {
               verror("Track %s is a physical track",trackname.c_str());
            }
            verror("Track %s doesn't exist as a logical track",
                   trackname.c_str());
        }
        g_db->remove_logical_track(trackname.c_str(), Rf_asLogical(_update), Rf_asLogical(_rm_vars));
        vdebug("Removed logical track: %s", trackname.c_str());

    } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }

    rreturn(R_NilValue);
}

SEXP emr_is_logical(SEXP _track, SEXP _envir) {
    try {
        Naryn naryn(_envir);

        if (!Rf_isString(_track) || Rf_length(_track) != 1)
            verror("'track' argument must be a string");

        string trackname = {CHAR(Rf_asChar(_track))};
        if (g_db->logical_track(trackname)) {
            rreturn(Rf_ScalarLogical(true));
        }

        rreturn(Rf_ScalarLogical(false));

    } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }

    rreturn(R_NilValue);
}

SEXP emr_logical_track_info(SEXP _track, SEXP _envir) {
    try {
        Naryn naryn(_envir);

        // check the arguments
        if (!Rf_isString(_track) || Rf_length(_track) != 1)
            verror("Track argument is not a string");

        enum { SOURCE, VALUES, NUM_COLS };

        const char *COL_NAMES[NUM_COLS] = {"source", "values"};

        const char *trackname = CHAR(STRING_ELT(_track, 0));
        SEXP answer;
        SEXP names, rsource, rvalues;

        const EMRLogicalTrack *track = g_db->logical_track(trackname);        

        if (!track) {
            if (g_db->track(trackname)) {
                verror("Track %s is a physical track", trackname);
            }

            verror("Logical track %s does not exist", trackname);
        }

        rprotect(answer = RSaneAllocVector(VECSXP, NUM_COLS));
        rprotect(names = RSaneAllocVector(STRSXP, NUM_COLS));

        rprotect(rsource = RSaneAllocVector(STRSXP, 1));
        SET_STRING_ELT(rsource, 0, Rf_mkChar(track->source.c_str()));

        unsigned num_values = track->values.size();        

        if (num_values > 0) {
            rprotect(rvalues = RSaneAllocVector(INTSXP, num_values));

            for (vector<int>::const_iterator iid = track->values.begin();
                 iid != track->values.end(); ++iid) {
                uint64_t index = iid - track->values.begin();
                INTEGER(rvalues)[index] = *iid;                
            }
        } else {
            rprotect(rvalues = RSaneAllocVector(NILSXP, 1));
        }

        for (int i = 0; i < NUM_COLS; ++i)
            SET_STRING_ELT(names, i, Rf_mkChar(COL_NAMES[i]));

        SET_VECTOR_ELT(answer, SOURCE, rsource);
        SET_VECTOR_ELT(answer, VALUES, rvalues);
        Rf_setAttrib(answer, R_NamesSymbol, names);

        return answer;
    } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }
    return R_NilValue;
}

SEXP emr_expr_logical_tracks(SEXP _expr, SEXP _envir) {
    try {
        Naryn naryn(_envir);

        // check the arguments
        if (!Rf_isString(_expr) || Rf_length(_expr) != 1)
            verror("Expression argument is not a string");

        string expr(CHAR(STRING_ELT(_expr, 0)));
        vector<string> logical_tracks;

        vector<string> logical_track_names = g_db->logical_track_names();

        for (auto itrack =
                 logical_track_names.begin();
             itrack < logical_track_names.end(); ++itrack) {
            uint64_t pos = 0;

            while ((pos = expr.find(*itrack, pos)) != string::npos) {                
                if (NRTrackExpressionVars::is_var(expr, pos, pos + itrack->size())){                
                    logical_tracks.push_back(string(*itrack));
                    break;
                }
                pos += itrack->size();
            }
        }

        SEXP answer;

        rprotect(answer = RSaneAllocVector(STRSXP, logical_tracks.size()));
        for (auto itrack_name = logical_tracks.begin();
             itrack_name < logical_tracks.end(); ++itrack_name)
            SET_STRING_ELT(answer, itrack_name - logical_tracks.begin(),
                           Rf_mkChar(itrack_name->c_str()));

        return answer;
    } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }
    return R_NilValue;
}

SEXP emr_expr_physical_tracks(SEXP _expr, SEXP _envir) {
    try {
        Naryn naryn(_envir);

        // check the arguments
        if (!Rf_isString(_expr) || Rf_length(_expr) != 1)
            verror("Expression argument is not a string");

        string expr(CHAR(STRING_ELT(_expr, 0)));
        vector<string> tracks;
     
        for(auto db_id = g_db->rootdirs().begin(); db_id != g_db->rootdirs().end(); db_id++){
            for (vector<string>::const_iterator itrack = g_db->track_names(*db_id).begin(); itrack < g_db->track_names(*db_id).end(); ++itrack) {

                uint64_t pos = 0;

                while ((pos = expr.find(*itrack, pos)) != string::npos) {
                  if (NRTrackExpressionVars::is_var(expr, pos, pos + itrack->size())){                 
                            tracks.push_back(string(*itrack));
                            break;
                        }
                        pos += itrack->size();
                }
            }        
        }             

        SEXP answer;

        rprotect(answer = RSaneAllocVector(STRSXP, tracks.size()));
        for (auto itrack_name = tracks.begin();
                itrack_name < tracks.end(); ++itrack_name)
            SET_STRING_ELT(answer, itrack_name - tracks.begin(),
                            Rf_mkChar(itrack_name->c_str()));

        return answer;
        }
        catch (TGLException &e) {
            rerror("%s", e.msg());
        }
        catch (const bad_alloc &e) {
            rerror("Out of memory");
        }
    return R_NilValue;
}

SEXP emr_expr_virtual_tracks(SEXP _expr, SEXP _envir) {
    try {
        Naryn naryn(_envir);

        // check the arguments
        if (!Rf_isString(_expr) || Rf_length(_expr) != 1)
            verror("Expression argument is not a string");

        string expr(CHAR(STRING_ELT(_expr, 0)));
        vector<string> tracks;
        SEXP emr_vtracks = R_NilValue;

        SEXPCleaner emr_vtracks_cleaner(emr_vtracks);
        vector<SEXP> rvtracknames;
        vector<SEXP> vtracks;

        // retrieve virtual track names (virtual tracks are at a variable called EMR_VTRACKS in the .naryn environment)        
        rprotect(emr_vtracks = R_getVarEx(Rf_install("EMR_VTRACKS"), R_getVar(Rf_install(".naryn"), g_naryn->env(), (Rboolean)TRUE), (Rboolean)TRUE, R_NilValue));

        if (!Rf_isNull(emr_vtracks) && !Rf_isSymbol(emr_vtracks)) {
            if (!Rf_isVector(emr_vtracks)){
                verror(
                    "Invalid format of EMR_VTRACKS variable (1).\n"
                    "To continue working with virtual tracks please remove "
                    "this variable from the .naryn environment.");
            }

            vtracks.push_back(emr_vtracks);
            SEXP vtracknames = Rf_getAttrib(vtracks.back(), R_NamesSymbol);

            if (!Rf_isVector(vtracks.back()) ||
                (Rf_length(vtracks.back()) && !Rf_isString(vtracknames)) ||
                (Rf_length(vtracknames) != Rf_length(vtracks.back()))){
                verror(
                    "Invalid format of EMR_VTRACKS variable (2).\n"
                    "To continue working with virtual tracks please "
                    "remove this variable from the .naryn environment.");
            }

            rvtracknames.push_back(vtracknames);
        }

        // look for virtual tracks
        for (uint64_t i = 0; i < vtracks.size(); ++i) {
            if (Rf_isString(rvtracknames[i])) {
                for (int itrack = 0; itrack < Rf_length(rvtracknames[i]);
                     ++itrack) {
                    string track = CHAR(STRING_ELT(rvtracknames[i], itrack));
                    uint64_t pos = 0;

                    while ((pos = expr.find(track, pos)) != string::npos) {
                        if (NRTrackExpressionVars::is_var(expr, pos, pos + track.size())){
                            tracks.push_back(track);
                            break;
                        }
                        pos += track.size();
                    }
                }
            }
        }

        SEXP answer;

        rprotect(answer = RSaneAllocVector(STRSXP, tracks.size()));
        for (auto itrack_name = tracks.begin(); itrack_name < tracks.end();
             ++itrack_name)
            SET_STRING_ELT(answer, itrack_name - tracks.begin(),
                           Rf_mkChar(itrack_name->c_str()));

        return answer;
    } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }
    return R_NilValue;
}


SEXP emr_ltrack_dependencies(SEXP _track, SEXP _envir) {
    try {
        Naryn naryn(_envir);
        vector<string> logical_dependent_tracks;

        if (!Rf_isString(_track) || Rf_length(_track) != 1)
            verror("'track' argument must be a string");

        string trackname = {CHAR(Rf_asChar(_track))};
        logical_dependent_tracks = g_db->dependent_logical_tracks(trackname);

        SEXP answer;

        rprotect(answer = RSaneAllocVector(STRSXP, logical_dependent_tracks.size()));
        for (auto itrack_name = logical_dependent_tracks.begin(); itrack_name < logical_dependent_tracks.end();
             ++itrack_name)
            SET_STRING_ELT(answer, itrack_name - logical_dependent_tracks.begin(),
                           Rf_mkChar(itrack_name->c_str()));

        return answer;

    } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }

    rreturn(R_NilValue);
}


}

