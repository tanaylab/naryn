#ifndef EMRDB_H_INCLUDED
#define EMRDB_H_INCLUDED

#include <map>
#include <memory>
#include <set>
#include <sys/mman.h>
#include <unordered_map>
#include <unordered_set>
#include <unistd.h>
#include <vector>
#include <algorithm>

#include "EMR.h"
#include "HashFunc.h"
#include "naryn.h"
#include "EMRLogicalTrack.h"
#include "EMRTrackData.h"

using namespace std;

class BufferedFile;
class EMRTrack;

class EMRDb {
public:
    typedef unordered_set<unsigned> IdsSubset;
    typedef map<string, string> TrackAttrs;
    typedef map<string, TrackAttrs> Track2Attrs;

    struct TrackInfo {
        EMRTrack        *track;
        string           filename;
        struct timespec  timestamp;
        string           db_id; // holds the current db which holds the track data.
        vector<string>   dbs; // holds the ids of all the other dbs in which the track appears. 
        bool             overridden;

        TrackInfo(EMRTrack *_track, const string &_filename, const struct timespec &_timestamp, string db_id) :
            track(_track), filename(_filename), timestamp(_timestamp), db_id(db_id), overridden(0) {}
    };

    static const string TRACK_FILE_EXT;    
    static const string TRACK_ATTRS_FILE_EXT;
    static const string LOGICAL_TRACK_FILE_EXT;

    ~EMRDb();
    
    const string &grootdir() { return m_rootdirs[0]; }
    const string &urootdir() { return m_rootdirs[0]; }
    const char* dob_trackname() { return DOB_TRACKNAME; }

	EMRTrack *track(const string &track);
    const bool track_exists(const string &track) {
        return (m_tracks.find(track) != m_tracks.end());
    }
    const EMRLogicalTrack *logical_track(const string &track);
    // The source of an existing logical track. Raises an error if there is no such track.
    EMRTrack *logical_track_source(const string &ltrack);
    const bool logical_track_exists(const string &track) {
        return (m_logical_tracks.find(track) != m_logical_tracks.end());
    }
    const TrackInfo *track_info(const string &track);
    const vector<string> &track_names(string db_id) { return m_track_names[db_id]; }
    const bool track_name_exists(const string &track, const string &db_id) {
        return (std::find(m_track_names[db_id].begin(), m_track_names[db_id].end(), track) != m_track_names[db_id].end());
    }
    const vector<string> &rootdirs() { return m_rootdirs; }

    const vector<string> logical_track_names() { 
        vector<string> ltrack_names;
        ltrack_names.reserve(m_logical_tracks.size());
        for (auto ltrack : m_logical_tracks) {
            ltrack_names.push_back(ltrack.first);
        }
        return ltrack_names;
    }

    // The logical tracks that are moved or removed together with the track. There are none if it hides a
    // track of the global db, which stays their source.
    const vector<string> dependent_logical_tracks(const string &src) {
        vector<string> dependent_ltracks;
        const TrackInfo *info = track_info(src);

        if (info && info->db_id != m_rootdirs[0] && !access(track_filename(m_rootdirs[0], src).c_str(), F_OK))
            return dependent_ltracks;

        dependent_ltracks.reserve(m_logical_tracks.size());
        for (auto ltrack : m_logical_tracks) {
            if((string)ltrack.second.get_source() == src) {
                dependent_ltracks.push_back(ltrack.first);
            }
        }
        return dependent_ltracks;
    }

    static void check_track_name(const string &track);

    string logical_track_filename(const string &track_name) const {
        return logical_tracks_dir() + string("/") + track_name +
               LOGICAL_TRACK_FILE_EXT;
    }

    // Sets roots - 
    // Loads track list files and tracks (if load_on_demand==false).
    // If track list file is missing => builds it.
    // Removes outdated tracks from the memory.

    void init(const vector<string>& rootdirs, const vector<bool>& dirs_load_on_demand, const bool& do_reload);

    // Same as init, but roots must be set already.
    // Intended to be called at the beginning of each transaction.
    // if force is true, refresh rereads .naryn files even if ts
    // hasn't changed.

    void refresh(bool force=false);

    // Rescans file directory and rebuilds track list file.
    // Loads tracks, if load_on_demand==false.
    // Removes outdated tracks from the memory.
    // Should be called when track list file is suspected to be out of sync
    // with the tracks.
    void reload();

    void load_track(const char *track_name, const string& db_id);
    
    // Unloads the track from internal state and updates .naryn file
    // If soft is set to true, unload track does not update .naryn file, used mainly for overriding mechanism
    void unload_track(const char *track_name, const bool& overridden=true, const bool& soft=false);

    // Creates logical tracks. If one of them fails, the ones that precede it stay.
    void create_logical_tracks(const vector<pair<string, EMRLogicalTrack>> &tracks);

    // Renames a logical track, with its attributes and variables
    void move_logical_track(const string &src, const string &tgt);

    // Replaces the source of logical tracks. The global db must be locked (see lock_tracks).
    void set_logical_tracks_source(const vector<string> &tracks, const string &source);

    void remove_logical_track(const char *track_name, const bool& update, bool rm_vars);

    // Brings the given logical tracks in the logical track list file in line with their own files: a
    // track that has one is listed, a track that does not is removed. The list is re-read under the
    // lock, so the changes other sessions made to it are kept.
    void update_logical_tracks_file(const vector<string> &tracks);

    // clear loaded logical tracks
    void clear_logical_tracks();

    // Returns tracks attributes.
    // Prefer this method over EMRTrack::load_attrs as the current method
    // might return cached attributes thus eliminating the need for a file
    // access.
    Track2Attrs get_tracks_attrs(const vector<string> &tracks,
                                    vector<string> &attrs);

    // Sets attribute attrs[i] of tracks[i] to (*vals)[i]; if vals == NULL, the attributes are removed
    void set_tracks_attrs(const vector<string> &tracks, const vector<string> &attrs,
                          const vector<string> *vals);

    // Writer locks that are held until the end of the scope. Taken by the order they are given, and then
    // a shared lock of shared_filename, which keeps other sessions from writing to it.
    class WriterLocks {
    public:
        WriterLocks(EMRDb &db, const vector<string> &filenames, const string &shared_filename = "");
        ~WriterLocks() { release(); }
        WriterLocks(const WriterLocks &) = delete;
        WriterLocks &operator=(const WriterLocks &) = delete;

    private:
        EMRDb      &m_db;
        vector<int> m_fds;

        void release();
    };

    // Keeps other sessions from creating, replacing, moving or removing tracks of the dbs (in the global
    // db also logical tracks) and, if with_attrs, from changing their attributes. Reads the current state of what is locked.
    // new_name: a track is going to get a name in one of the dbs. Logical tracks are not created then, also
    // when the global db is not one of db_ids.
    unique_ptr<WriterLocks> lock_tracks(const set<string> &db_ids, bool with_attrs, bool new_name);

    // Raises an error if the track is patients.dob and a query is running: the query goes on with the ids it
    // has started with, so new records would be checked against the old ids.
    static void check_dob_change(const string &track);

    // Raises an error if the track may not be written to db_id. Returns true if it is going to
    // override the track of another db.
    bool check_track_write(const string &track, const string &db_id, bool override);

    // Writes the track file and adds the track to the db
    void write_track(const string &track, const string &db_id, bool categorical, EMRTrackData<float> &data, bool override);

    // The variables of a track are in the directory of its file: the db, or logical_tracks_dir(). They are
    // changed together with the track, while the db is locked (see lock_tracks): otherwise the variables of
    // another track of the same name might be moved or removed.
    void remove_vars(const string &dir, const string &track);

    // Moves the file to the variable of R of an existing track. filename NULL: removes the variable.
    void change_var(const string &track, const string &var, const char *filename);
    void move_vars(const string &src_dir, const string &src_track, const string &tgt_dir, const string &tgt_track);

    // The attributes of the dbs must be locked (see lock_tracks)
    void remove_track_attrs(const string &db_id, const string &track);
    void move_track_attrs(const string &src_db_id, const string &src_track, const string &tgt_db_id, const string &tgt_track);

    unsigned id(uint64_t idx);
    uint64_t id2idx(unsigned id);  // returns id index given id
    bool id_exists(unsigned id);
    unsigned num_ids();

    const IdsSubset &ids_subset() const { return m_ids_subset; }
    const string &ids_subset_src() const { return m_ids_subset_src; }
    double ids_subset_fraction() const { return m_ids_subset_fraction; }
    bool ids_subset_complementary() const {
        return m_ids_subset_complementary; }

    void ids_subset(vector<unsigned> &ids, const char *src, double fraction, bool complementary);
    bool is_in_subset(unsigned id) const { return m_ids_subset.empty() || m_ids_subset.find(id) != m_ids_subset.end(); }
    void clear_ids_subset(bool warn);
    int get_db_idx(const string& db_id);

    // Frees the tracks that were removed from the memory during the session (see unload)
    void free_replaced_tracks();

    // Releases all the writer locks
    void release_writer_locks() {
        while (!m_held_lock_fds.empty())
            release_writer_lock(m_held_lock_fds.begin()->first);
    }
    // Records db_id as another db holding a copy of a track, keeping
    // TrackInfo::dbs ordered by db priority and free of duplicates.
    void add_db(vector<string> &dbs, const string &db_id);

protected:
	typedef unordered_map<string, TrackInfo> Name2Track;
    typedef unordered_map<string, EMRLogicalTrack> Name2LogicalTrack;
    typedef unordered_map<unsigned, uint64_t> Id2Idx;

    static const char *TRACK_LIST_FILENAME;
    static const char *TRACKS_ATTRS_FILENAME;
    static const char *LOGICAL_TRACKS_FILENAME;
    static const char *DOB_TRACKNAME;
    static const char *IDS_FILENAME;
    static const int   IDS_SIGNATURE;

    unsigned          m_transact_id{1};
    Name2Track        m_tracks;
    unordered_map<string, FileStamp> m_logical_tracks_ts;
    Name2LogicalTrack m_logical_tracks;

    vector<string>                              m_rootdirs;
    vector<bool>                                m_load_on_demand;
    unordered_map<string, FileStamp>      m_track_list_ts;
    unordered_map<string, FileStamp>      m_tracks_attrs_ts;
    unordered_map<string, vector<string>>       m_track_names;
    unordered_map<string, Track2Attrs>          m_track2attrs;
    

    IdsSubset        m_ids_subset;
    string           m_ids_subset_src;
    double           m_ids_subset_fraction;
    bool             m_ids_subset_complementary;
    void            *m_shmem_ids{MAP_FAILED};
    uint64_t           m_shmem_ids_size;
    FileStamp        m_ids_ts;
    struct timespec  m_dob_ts{0, 0};
    unsigned         m_ids_transact_ts{0}; // transact timestamp for ids: if differs from m_transact_ids, ids are reloaded
    unsigned        *m_ids{NULL};
    uint64_t           m_num_ids{0};
    Id2Idx           m_id2idx;

    
    string track_filename(string db_id, const string &track_name) const { return db_id + string("/") + track_name + TRACK_FILE_EXT; }
    string track_attrs_filename(string db_id, const string &track_name) const { return db_id + string("/.") + track_name + TRACK_ATTRS_FILE_EXT; }
    string logical_track_attrs_filename(const string &track_name) const { return logical_tracks_dir() + string("/.") + track_name + TRACK_ATTRS_FILE_EXT; }
    string logical_tracks_dir() const { return m_rootdirs[0] + string("/logical"); }    
    string track_list_filename(string db_id) const { return db_id + "/" + TRACK_LIST_FILENAME; }
    string tracks_attrs_filename(string db_id) const { return db_id + "/" + TRACKS_ATTRS_FILENAME; }    
    string logical_tracks_filename() const { return m_rootdirs[0] + "/" + LOGICAL_TRACKS_FILENAME;}
    string ids_filename() const { return m_rootdirs[0] + "/" + IDS_FILENAME; }

    // Helper to acquire a persistent lock file for writing. Reentrant: a nested acquire of a
    // path this process already holds returns -1 and releases nothing, because closing any fd
    // on a file drops all of the process's fcntl locks on it.
    // shared: a lock that several sessions can hold together, but not with a writer. The user might not be
    // allowed to write to the file: if there is no lock file yet, -1 is returned and nothing is locked.
    int acquire_writer_lock(const string &base_filename, bool shared = false);
    void release_writer_lock(int fd);

    // Writer locks currently held by this process, by lock-file path and by fd. Not guarded by
    // a mutex: naryn runs single-threaded under R.
    std::set<string> m_held_lock_paths;
    std::map<int, string> m_held_lock_fds;

    // Tracks that are no longer in m_tracks. The query that is running might still use them: they are
    // freed when it ends.
    vector<EMRTrack *> m_replaced_tracks;

    // Removes the track of info from the memory
    void unload(TrackInfo &info);

    // make sure that rootdirs are readable
    void validate_rootdirs(const vector<string> &rootdirs);

    // clear tracks from irrelevant resources by resource idx
    void clear(string db_id);

    void clear_ids();

    void cache_tracks();

    // Scans root directory for tracks, creates track list file with the gathered data.
    void create_track_list_file(string db_id, BufferedFile *pbf);

    // Writes data into track list file.
    void update_track_list_file(const Name2Track &tracks, string db_id, BufferedFile &pbf);

    // Scans logical tracks directory for logical tracks, updates track list file with the gathered data.
    void load_logical_tracks_from_disk();

    // Loads track list file. If corrupted or missing, recreates it.
    // Removes outdated tracks from memory.
    void load_track_list(string db_id, BufferedFile *pbf, bool force=false);

    // Loads logical track list. If corrupted or missing, recreates it.
    void load_logical_tracks(bool force=false);

    // Writes the logical tracks in memory into the logical track list file.
    void write_logical_tracks_file();

    // Scans root directory for tracks attributes, creates tracks attributes file with the gathered data.
    void create_tracks_attrs_file(string db_id);

    // Loads track attributes file. If corrupted or missing, recreates it.
    void load_tracks_attrs(string db_id);

    // Reads the track list of the db (and of the logical tracks, if they are in this db), whether or
    // not the files have changed
    void reread_track_lists(const string &db_id);

    // Writes the attributes file of a track, and the attributes to memory
    void save_track_attrs(const string &db_id, const string &track, const string &filename, const TrackAttrs &attrs);

    // Writes the attributes in memory into the tracks attributes file.
    void update_tracks_attrs_file(string db_id);

    void create_ids_file();
    void load_ids();

    // Rebuilds ids file if dob track has changed. Returns true if file was rebuilt or false if ids file is up-to-date.
    bool rebuild_ids_file_on_dob_change();
};

extern EMRDb *g_db;


//---------------------------------------- IMPLEMENTATION --------------------------------------------

inline unsigned EMRDb::id(uint64_t idx){
    if (m_ids_transact_ts != m_transact_id)
        load_ids();
    return m_ids[idx];
}

inline uint64_t EMRDb::id2idx(unsigned id){
    if (m_ids_transact_ts != m_transact_id)
        load_ids();
    auto itr = m_id2idx.find(id);
    if (itr == m_id2idx.end())
        verror("Id %u that was generated during the iteration does not exist in '%s' track.\n"
               "Make sure the iterator / filter are based on a source containing only the valid ids.", id, DOB_TRACKNAME);
    return itr->second;
}

inline bool EMRDb::id_exists(unsigned id){
    if (m_ids_transact_ts != m_transact_id)
        load_ids();
    return m_id2idx.find(id) != m_id2idx.end();
}

inline unsigned EMRDb::num_ids(){
    if (m_ids_transact_ts != m_transact_id)
        load_ids();
    return m_num_ids;
}

#endif

