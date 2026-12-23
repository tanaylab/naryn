#include <limits>
#include <stdlib.h>
#include <unistd.h>

#include "EMRDb.h"
#include "EMRTrack.h"
#include "FileUtils.h"
#include "naryn.h"
#include "NRPoint.h"
#include "strutil.h"

extern "C" {

SEXP emr_import(SEXP _track, SEXP _db_id, SEXP _categorical, SEXP _src, SEXP _add, SEXP _override, SEXP _remove_unknown, SEXP _envir)
{
    try {
        Naryn naryn(_envir);

        if (!Rf_isString(_track) || Rf_length(_track) != 1)
            verror("'track' argument must be a string");

        bool do_add = Rf_asLogical(_add);
        string trackname = { CHAR(Rf_asChar(_track)) };
        bool is_patients_dob = trackname == string(g_db->dob_trackname());
        bool patients_dob_exists;
        bool categorical;
        bool toverride = Rf_asLogical(_override);
        bool remove_unknown = Rf_asLogical(_remove_unknown);
        string db_id;
        EMRTrackData<float> data;
        
        if (do_add) {
            const EMRDb::TrackInfo *track_info = g_db->track_info(trackname);

            if (!track_info){
                verror("Track %s not found", trackname.c_str());
            }

            db_id = track_info->db_id;
        } else {
            
            if (!Rf_isLogical(_categorical) || Rf_length(_categorical) != 1 || Rf_asLogical(_categorical) == NA_LOGICAL)
                verror("'categorical' argument must be logical");

            if (!Rf_isString(_db_id) || Rf_length(_db_id) != 1)
                verror("'db_id' (space) argument must be a string");

            categorical = Rf_asLogical(_categorical);
            db_id = CHAR(Rf_asChar(_db_id));

            if (g_db->get_db_idx(db_id) == -1) {
                verror("%s directory is not set", db_id.c_str());
            }

            g_db->check_track_write(trackname, db_id, toverride);

            string track_filename = db_id + string("/") + trackname + EMRDb::TRACK_FILE_EXT;

            // A stray file with no track registered for it: still refuse to clobber it silently,
            // but override is an explicit "rewrite this track", so let it through.
            if (!toverride && access(track_filename.c_str(), F_OK) != -1)
                verror("File %s already exists", track_filename.c_str());
        }

        if (Rf_isString(_src)) {
            if (Rf_length(_src) != 1)
                verror("Invalid format of 'src' argument");

            const char *filename = CHAR(Rf_asChar(_src));

            BufferedFile bfile;
            vector<string> fields;
            int lineno = 0;
            char *endptr;
            long id;
            long hour;
            long ref;
            float val;

            if (bfile.open(filename, "r")){
                verror("Failed to open file %s for reading: %s", filename, strerror(errno));
            }

            while (1) {
                lineno += split_line_by_space_chars(bfile, fields, NRPoint::NUM_PVAL_COLS);

                if (fields.size() != NRPoint::NUM_PVAL_COLS) {
                    if (bfile.eof() && fields.empty())
                        break;

                    if (bfile.error())
                        verror("Reading file %s: %s", filename, strerror(errno));

                    if (fields.size() >= 1 && fields[0].size() && fields[0][0] == '#')     // skip comments (lines that begin with #)
                        continue;

                    verror("%s, line %d: file has invalid format", filename, lineno);
                }

                id = strtol(fields[NRPoint::ID].c_str(), &endptr, 10);
                if (*endptr || id < 0 || id > numeric_limits<int>::max()){
                    verror("%s, line %d: invalid id", filename, lineno);
                }
                hour = strtol(fields[NRPoint::TIME].c_str(), &endptr, 10);
                if (*endptr || hour < 0 || hour > (long)EMRTimeStamp::MAX_HOUR){
                    verror("%s, line %d: invalid time", filename, lineno);
                }

                ref = strtol(fields[NRPoint::REF].c_str(), &endptr, 10);
                if (*endptr || (ref < 0 && ref != -1) || ref > EMRTimeStamp::MAX_REFCOUNT){
                    verror("%s, line %d: invalid reference", filename, lineno);
                }

                val = strtod(fields[NRPoint::VALUE].c_str(), &endptr);
                if (*endptr){
                    verror("%s, line %d: invalid data format", filename, lineno);
                }

                data.add(id, EMRTimeStamp((EMRTimeStamp::Hour)hour, (EMRTimeStamp::Refcount)ref), val);

                check_interrupt();
            }
        } else {            
            NRPoint::convert_rpoints_vals(_src, data, "'src': ");
        }

        unique_ptr<EMRDb::WriterLocks> locks;

        if (do_add) {
            // The track stays locked until it is written: otherwise the records that another session
            // adds in the meantime are lost.
            locks = g_db->lock_tracks({db_id}, false);

            const EMRDb::TrackInfo *track_info = g_db->track_info(trackname);

            if (!track_info || track_info->db_id != db_id)
                verror("Track %s not found", trackname.c_str());

            // from the file, as the timestamp of the track in memory may miss a recent change
            unique_ptr<EMRTrack> track(EMRTrack::unserialize(trackname.c_str(), track_info->filename.c_str()));
            EMRTrackData<float> track_data;

            categorical = track->is_categorical();
            track->data_recs(track_data);
            data.data.insert(data.data.begin(), track_data.data.begin(), track_data.data.end());
        }

        // deal with patients.dob unknown ids
        patients_dob_exists = g_db->track_name_exists(g_db->dob_trackname(), db_id);

        if (!is_patients_dob && patients_dob_exists) {
            if (remove_unknown) {
                data.data.erase(std::remove_if(data.data.begin(), data.data.end(),
                                           [](const EMRTrackData<float>::DataRec& v) { return !g_db->id_exists(v.id); }),
                            data.data.end());
            } else {
                for (size_t i = 0; i < data.data.size(); i++) {
                    if (!g_db->id_exists(data.data[i].id)) {
                        verror("id %d does not exist in the database (in '%s' track)", data.data[i].id, g_db->dob_trackname());
                    }
                }
            }
        }


        g_db->write_track(trackname, db_id, categorical, data, do_add || toverride);
        } catch (TGLException &e) {
        rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }

    rreturn(R_NilValue);
}

}
