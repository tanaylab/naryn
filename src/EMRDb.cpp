#include "EMRDb.h"

#include <dirent.h>
#include <fcntl.h>
#include <limits.h>
#include <signal.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <unistd.h>
#include <utime.h>

#include <fstream>
#include <iomanip>
#include <numeric>
#include <algorithm>

#include "BufferedFile.h"
#include "EMRProgressReporter.h"
#include "EMRTrack.h"
#include "FileUtils.h"
#include "strutil.h"

const string EMRDb::TRACK_FILE_EXT(".nrtrack");
const string EMRDb::TRACK_ATTRS_FILE_EXT(".attrs");
const string EMRDb::LOGICAL_TRACK_FILE_EXT(".ltrack");
const char *EMRDb::TRACK_LIST_FILENAME = ".naryn";
const char *EMRDb::TRACKS_ATTRS_FILENAME = ".attrs";
const char *EMRDb::LOGICAL_TRACKS_FILENAME = ".logical_tracks";
const char *EMRDb::DOB_TRACKNAME = "patients.dob";
const char *EMRDb::IDS_FILENAME = ".ids";
const int EMRDb::IDS_SIGNATURE = 0xC0FFEE;

EMRDb *g_db = NULL;

EMRDb::~EMRDb() {
    clear_ids();
    for (Name2Track::iterator itrack = m_tracks.begin();
         itrack != m_tracks.end(); ++itrack) {
        delete itrack->second.track;
    }
    free_replaced_tracks();
}

void EMRDb::free_replaced_tracks() {
    for (EMRTrack *track : m_replaced_tracks)
        delete track;
    m_replaced_tracks.clear();
}

void EMRDb::unload(TrackInfo &info) {
    if (info.track)
        m_replaced_tracks.push_back(info.track);
    info.track = NULL;
}

EMRTrack *EMRDb::track(const string &track) {

    Name2Track::iterator itrack = m_tracks.find(track);
    if (itrack == m_tracks.end())
        return NULL;
    if (!itrack->second.track)
    {
        itrack->second.track = EMRTrack::unserialize(
            track.c_str(), itrack->second.filename.c_str());
        if (itrack->second.track->timestamp() > itrack->second.timestamp)
        {
#ifdef RNARYN
            vwarning(
                "Track %s seems to be modified outside of naryn.\n"
                "This might slow down the performance.\n"
                "Please call emr_db.reload to fix the problem",
                track.c_str());
#else
            vwarning(
                "Track %s seems to be modified outside of naryn.\n"
                "This might slow down the performance.\n"
                "Please call db_reload to fix the problem",
                track.c_str());
#endif
        }
    }
    return itrack->second.track;
}

const EMRLogicalTrack *EMRDb::logical_track(const string &track) {
    Name2LogicalTrack::iterator itrack = m_logical_tracks.find(track);

    if (itrack == m_logical_tracks.end())
        return NULL;

    return (&itrack->second);
}

EMRTrack *EMRDb::logical_track_source(const string &ltrack) {
    const string &source = m_logical_tracks.at(ltrack).source;
    EMRTrack *res = track(source);

    if (!res)
        verror("Source track %s of logical track %s does not exist", source.c_str(), ltrack.c_str());
    return res;
}

const EMRDb::TrackInfo *EMRDb::track_info(const string &track) {
    Name2Track::iterator itrack = m_tracks.find(track);
    return itrack == m_tracks.end() ? NULL : &itrack->second;
}

void EMRDb::check_track_name(const string &track) {
    if (track.empty() || track[0] == '.' ||
        (track.length() >= TRACK_FILE_EXT.length() &&
         !track.compare(track.length() - TRACK_FILE_EXT.length(),
                        TRACK_FILE_EXT.length(), TRACK_FILE_EXT)))
        verror("Invalid track name: \"%s\"", track.c_str());
}

void EMRDb::cache_tracks() {
    if (std::all_of(m_load_on_demand.begin(), m_load_on_demand.end(), [](bool v) { return v; })) {
        return;
    }

    // If load_on_demand==false, load all the missing tracks into memory.
    EMRProgressReporter progress;
    bool outdated_db = false;
    vector<int> track_names_sizes;
    int progress_length;

    for (int db_idx = 0; db_idx < (int)m_rootdirs.size(); db_idx++) {
        track_names_sizes.push_back((m_track_names[m_rootdirs[db_idx]].size() * (!m_load_on_demand[db_idx])));
    }

    progress_length = std::accumulate(track_names_sizes.begin(),
                                      track_names_sizes.end(), 
                                      decltype(track_names_sizes)::value_type(0)
                        );

    progress.init(progress_length, 1);

    for (int db_idx = 0; db_idx < (int)m_rootdirs.size(); ++db_idx)
    {
        if (m_load_on_demand[db_idx])
            continue;

        vdebug("Caching %s tracks", m_rootdirs[db_idx].c_str());

        int n = 0;

        for (auto &track : m_tracks)
        {
            if (!track.second.track && 
                (!access(track.second.filename.c_str(), F_OK) || errno != ENOENT) &&
                track.second.db_id == m_rootdirs[db_idx]) {
                track.second.track = EMRTrack::unserialize(
                    track.first.c_str(), track.second.filename.c_str());
                if (n++ < 5)
                    vdebug("Track %s cached", track.first.c_str());
                if (track.second.track->timestamp() > track.second.timestamp)
                    outdated_db = true;
            }
            if (n > 5)
                vdebug("%d tracks cached (only first 5 listed)", n);

            check_interrupt();
            progress.report(1);
        }

        if (db_idx == 0){
            // ignore errors while loading ids: dob track might be missing
            try{
                load_ids();
            }
            catch (...){
            }
        }
    }
    progress.report_last();

    if (outdated_db)
#ifdef RNARYN
        vwarning(
            "Database seems to be out of sync, which might slow down "
            "performance.\n"
            "Please call emr_db.reload to fix the problem");
#else
        vwarning(
            "Database seems to be out of sync, which might slow down "
            "performance.\n"
            "Please call db_reload to fix the problem");
#endif
}

void EMRDb::load_logical_tracks_from_disk() {
    DIR *dir = NULL;

    // Locked before the scan: a track created while it runs would be missing from its result
    int lock_fd = acquire_writer_lock(logical_tracks_filename());

    clear_logical_tracks();

    // scan directory structure
    struct dirent *dirp;
    char filename[PATH_MAX + 100];

    try
    {
        dir = opendir(logical_tracks_dir().c_str());
        if (!dir)
        {
            if (ENOENT == errno)
            {
                mkdir(logical_tracks_dir().c_str(),
                      S_IRUSR | S_IWUSR | S_IXUSR | S_IRGRP | S_IWGRP | S_IXGRP);
                dir = opendir(logical_tracks_dir().c_str());
            }
            if (!dir)
            {
                verror("Failed to open directory %s: %s",
                       logical_tracks_dir().c_str(), strerror(errno));
            }
        }

        while ((dirp = readdir(dir)))
        {
            struct stat fs;
            int len = strlen(dirp->d_name);

            snprintf(filename, sizeof(filename), "%s/%s", logical_tracks_dir().c_str(),
                    dirp->d_name);
            // A name can vanish between readdir and stat: metadata writes stage a
            // <file>.tmp.<host>.<pid> in this directory and rename it away, and NFS leaves
            // .nfsXXXX silly-rename entries that disappear when the last reader closes. Neither
            // is ours to index, and neither is an error - skip and carry on.
            if (stat(filename, &fs)) {
                if (errno == ENOENT)
                    continue;
                verror("Failed to stat file %s: %s", filename, strerror(errno));
            }

            // is it a normal file having file extension of a track?
            if (S_ISREG(fs.st_mode) &&
                (uint64_t)len > LOGICAL_TRACK_FILE_EXT.size() &&
                !strncmp(dirp->d_name + len - LOGICAL_TRACK_FILE_EXT.size(),
                         LOGICAL_TRACK_FILE_EXT.c_str(),
                         LOGICAL_TRACK_FILE_EXT.size()))
            {
                string ltrack_name(
                    dirp->d_name, 0, len - LOGICAL_TRACK_FILE_EXT.size());

                EMRLogicalTrack ltrack;

                if (!EMRLogicalTrack::unserialize(filename, ltrack))
                    continue; // removed since it was read from the directory

                if (ltrack.source.length() > 0)
                {
                    m_logical_tracks.emplace(ltrack_name, std::move(ltrack));
                }
                else
                {
                    vwarning(
                        "Invalid format of file %s. Please recreate the track and run emr_db.reload().",
                        filename);
                }
            }

            check_interrupt();
        }

        closedir(dir);
        dir = NULL;

        // write the results into logical track list file
        write_logical_tracks_file();
    }
    catch (...){
        if (dir){
            closedir(dir);
        }
        release_writer_lock(lock_fd);
        throw;
    }
    release_writer_lock(lock_fd);
}

void EMRDb::create_logical_tracks(const vector<pair<string, EMRLogicalTrack>> &tracks) {
    // Held from the checks until the list is written: otherwise another session might create a track of
    // the same name, in any of the dbs, or remove the source. The lists of tracks may be long and are read
    // again only if they have changed. The type of the source is checked by its file.
    WriterLocks locks(*this, {track_list_filename(m_rootdirs[0]), logical_tracks_filename()});
    for (const auto &rootdir : m_rootdirs)
        load_track_list(rootdir, NULL);
    load_logical_tracks(true);

    vector<string> created;
    exception_ptr error;

    mkdir(logical_tracks_dir().c_str(), 0770); // a new db of an older version does not have it

    for (const auto &name_ltrack : tracks) {
        const string &name = name_ltrack.first;
        EMRLogicalTrack ltrack = name_ltrack.second;

        try {
            if (!track_info(ltrack.source))
                verror("Source track %s not found", ltrack.source.c_str());
            const string source_filename = track_filename(m_rootdirs[0], ltrack.source);
            if (access(source_filename.c_str(), F_OK))
                verror("Source track %s is not in the global db", ltrack.source.c_str());
            if (ltrack.has_values() && !EMRTrack::is_categorical(source_filename.c_str()))
                verror("Source track is not categorical and values were passed");

            check_track_name(name);
            if (logical_track_exists(name) || track_exists(name) || !access(track_filename(m_rootdirs[0], name).c_str(), F_OK))
                verror("Track %s already exists", name.c_str());

            ltrack.serialize(logical_track_filename(name).c_str());
        } catch (...) {
            error = current_exception();
            break;
        }
        m_logical_tracks.emplace(name, ltrack);
        created.push_back(name);
    }

    // also after an error: the tracks that were created before it stay
    try {
        if (!created.empty())
            write_logical_tracks_file();
    } catch (...) {
        for (const auto &name : created) {
            unlink(logical_track_filename(name).c_str());
            m_logical_tracks.erase(name);
        }
        throw;
    }

    if (error)
        rethrow_exception(error);
}

void EMRDb::move_logical_track(const string &src, const string &tgt) {
    const string db_id = m_rootdirs[0];
    unique_ptr<WriterLocks> locks = lock_tracks({db_id}, true, true);

    if (!logical_track_exists(src))
        verror("Track %s does not exist", src.c_str());

    const TrackAttrs attrs = m_track2attrs[db_id][src];

    // the track is removed only when there is a complete one of the new name
    create_logical_tracks({{tgt, *logical_track(src)}});
    try {
        save_track_attrs(db_id, tgt, logical_track_attrs_filename(tgt), attrs);
        update_tracks_attrs_file(db_id);
        move_vars(logical_tracks_dir(), src, logical_tracks_dir(), tgt);
    } catch (...) {
        remove_logical_track(tgt.c_str(), true, false);
        throw;
    }
    remove_logical_track(src.c_str(), true, false);
}

void EMRDb::set_logical_tracks_source(const vector<string> &tracks, const string &source) {
    for (const auto &track : tracks) {
        EMRLogicalTrack ltrack = *logical_track(track);
        ltrack.source = source;
        ltrack.serialize(logical_track_filename(track).c_str());
    }
    update_logical_tracks_file(tracks);
}

void EMRDb::remove_logical_track(const char *track_name, const bool &update, bool rm_vars) {
    unique_ptr<WriterLocks> locks = lock_tracks({m_rootdirs[0]}, true, false);
    string filename = logical_track_filename(string(track_name));
    if (unlink(filename.c_str()) == -1)
    {
        if (errno != ENOENT)
        {
            verror("Failed to remove file %s: %s", filename.c_str(),
                   strerror(errno));
        }
    }

    if (update) {
        update_logical_tracks_file({track_name});
    } else {
        m_logical_tracks.erase(track_name);
    }
    save_track_attrs(m_rootdirs[0], track_name, logical_track_attrs_filename(track_name), TrackAttrs());
    update_tracks_attrs_file(m_rootdirs[0]);
    if (rm_vars)
        remove_vars(logical_tracks_dir(), track_name);
}

void EMRDb::update_logical_tracks_file(const vector<string> &tracks) {
    int lock_fd = acquire_writer_lock(logical_tracks_filename());

    try {
        // Other sessions may have changed the list since this one read it. It is always re-read: the
        // file's timestamp does not tell two writes apart if they are closer than the resolution of
        // the file system's clock.
        load_logical_tracks(true);

        for (const auto &track : tracks) {
            string filename = logical_track_filename(track);

            EMRLogicalTrack ltrack;

            m_logical_tracks.erase(track);
            if (EMRLogicalTrack::unserialize(filename.c_str(), ltrack)) {
                if (ltrack.source.empty())
                    verror("Invalid format of file %s", filename.c_str());
                m_logical_tracks.emplace(track, std::move(ltrack));
            }
        }

        write_logical_tracks_file();
    }
    catch (...) {
        clear_logical_tracks(); // not what the file holds: the next transaction reads it again
        release_writer_lock(lock_fd);
        throw;
    }
    release_writer_lock(lock_fd);
}

void EMRDb::write_logical_tracks_file() {
    BufferedFile bf;
    string filename = logical_tracks_filename();
    int lock_fd = acquire_writer_lock(filename);

    try {
        vdebug("Creating %s with %lu logical tracks", filename.c_str(),
               m_logical_tracks.size());
        if (bf.open(filename.c_str(), "w", false, true))
        {
            verror("Failed to open file %s: %s", filename.c_str(), strerror(errno));
        }

        for (auto const &ltracks : m_logical_tracks)
        {
            bf.write(ltracks.first.c_str(),
                     ltracks.first.size() + 1); // track name

            bf.write(ltracks.second.source.c_str(),
                     ltracks.second.source.size() + 1); // source track

            uint32_t num_values =
                (uint32_t)ltracks.second.values.size(); // number of attributes

            bf.write(&num_values, sizeof(num_values));
            if (!ltracks.second.values.empty())
            {
                bf.write(
                    ltracks.second.values.data(),
                    sizeof(int) * ltracks.second.values.size());
            }
        }

        if (bf.error())
            verror("Error while writing file %s: %s\n", bf.file_name().c_str(),
                   strerror(errno));

        // close() commits the staged file with a rename. If that fails the update is thrown
        // away and the old file stays, so it has to be reported like any other write error.
        if (bf.close())
            verror("Failed to commit file %s: %s", filename.c_str(), strerror(errno));
    }
    catch (...) {
        bf.discard();
        release_writer_lock(lock_fd);
        throw;
    }
    release_writer_lock(lock_fd);
}

void EMRDb::clear_logical_tracks() {
    m_logical_tracks.clear();    
    m_logical_tracks_ts[m_rootdirs[0]] = FileStamp();
}

void EMRDb::load_logical_tracks(bool force) {
    Name2LogicalTrack track_list;

    vdebug("Loading logical track list\n");

    BufferedFile bf;
    string filename = logical_tracks_filename();
    // we open the file and lock it
    if (bf.open(filename.c_str(), "r"))
    {
        if (errno != ENOENT)
        {
            verror("Failed to open file %s for reading: %s",
                   filename.c_str(), strerror(errno));
        }
        // if file doesn't exist - create it
        load_logical_tracks_from_disk();
        return;
    }

    struct stat fs;
    if (bf.stat(&fs) == -1)
        verror("stat failed on file %s: %s", bf.file_name().c_str(),
               strerror(errno));

    if (!force && m_logical_tracks_ts[m_rootdirs[0]] == FileStamp(fs))
    {
        vdebug("Up-to-date logical tracks are already in memory");
        bf.close();
        return;
    }

    clear_logical_tracks();

    if (bf.file_size())
    {
        int c;
        string buf;
        string track;
        string source;
        vector<int> values;
        uint32_t num_vals;
        enum
        {
            TRACK,
            SOURCE
        } token = TRACK;

        // the structure of file is track,source,number of values,values(if exists)
        while ((c = bf.getc()) != EOF)
        {
            if (c)
            {
                buf.push_back(c);
            }
            else
            { // end of track string
                if (token == TRACK)
                {
                    track = buf;
                    token = SOURCE;
                }
                else if (token == SOURCE)
                {
                    source = buf;
                    if (bf.read(&num_vals, sizeof(num_vals)) !=
                        sizeof(num_vals) ||
                        num_vals * sizeof(int) > (uint64_t)(bf.file_size() - bf.tell()))
                        break;
                    values.resize(num_vals);
                    if (num_vals && bf.read(values.data(), sizeof(int) * num_vals) != sizeof(int) * num_vals)
                        break;
                    m_logical_tracks.emplace(track, EMRLogicalTrack(source.c_str(), values));
                    token = TRACK;
                }
                buf.clear();
            }
        }

        if (bf.error())
            verror("Failed to read file %s: %s", bf.file_name().c_str(),
                   strerror(errno));

        if (c != EOF || token != TRACK || !buf.empty())
        {
            vwarning("Invalid format of file %s, rebuilding it",
                     bf.file_name().c_str());
            bf.close();
            load_logical_tracks_from_disk();
        }
        else
        {
            bf.close();

            m_logical_tracks_ts[m_rootdirs[0]] = FileStamp(fs);
            vdebug("Read %lu logical tracks", m_logical_tracks.size());

            if (g_naryn->debug()) {
                int n = 0;
                for (auto track : g_db->logical_track_names())
                {
                    vdebug("%d. %s\n", n + 1, track.c_str());
                    if (++n >= 5)
                    {
                        vdebug("(Only the first %d logical tracks are listed)\n", n);
                        break;
                    }
                }
            }
        }
    }
}

void EMRDb::clear_ids_subset(bool warn) {
    if (warn && !m_ids_subset.empty())
        vwarning("Current subset of ids will be reset");

    m_ids_subset.clear();
    m_ids_subset_fraction = 1;
    m_ids_subset_complementary = false;
}

void EMRDb::ids_subset(vector<unsigned> &ids, const char *src, double fraction,
                       bool complementary) {
    if (!(fraction >= 0 && fraction <= 1)) // NaN is refused too
        verror("Invalid value of fraction, must be in [0,1] range.");

    if ((fraction == 1 && complementary) || (fraction == 0 && !complementary))
        verror(
            "The subset is empty. Please choose a different fraction value.");

    if (!ids.size() && !complementary)
        verror("Source ids are empty.");

    uint64_t subset_size = (uint64_t)(ids.size() * fraction + .5);

    if ((!subset_size && !complementary) ||
        (subset_size == ids.size() && complementary))
        verror(
            "The subset is empty. Please choose a different fraction value.");

    clear_ids_subset(true);
    m_ids_subset_src = src;
    m_ids_subset_fraction = fraction;
    m_ids_subset_complementary = complementary;

    for (uint64_t i = 0; i < subset_size; ++i)
    {
        uint64_t idx = (uint64_t)(unif_rand() * (ids.size() - subset_size));

        if (!complementary)
            m_ids_subset.insert(ids[idx]);

        swap(ids[idx], ids[ids.size() - i - 1]);
    }

    if (complementary)
    {
        for (vector<unsigned>::const_iterator iid = ids.begin();
             iid != ids.end() - subset_size; ++iid)
            m_ids_subset.insert(*iid);
    }
}

void EMRDb::clear_ids() {
    if (m_shmem_ids != MAP_FAILED)
        munmap(m_shmem_ids, m_shmem_ids_size);
    m_shmem_ids = MAP_FAILED;

    m_ids_ts = FileStamp();
    m_dob_ts = {0, 0};
    m_ids_transact_ts = 0;
    m_ids = NULL;
    m_num_ids = 0;
    m_id2idx.clear();
}

void EMRDb::load_ids() {

    int fd = -1;

    try
    {
        vdebug("Loading ids...\n");

        string filename = ids_filename();
        struct stat sb;

        while (1)
        {
            if ((fd = open(filename.c_str(), O_RDONLY, 0)) == -1)
            {
                if (errno != ENOENT)
                    verror("Opening file %s: %s", filename.c_str(),
                           strerror(errno));
                create_ids_file();
                continue;
            }

            if (fstat(fd, &sb) == -1)
                verror("stat failed on file %s: %s", filename.c_str(),
                       strerror(errno));

            if (m_ids_ts == FileStamp(sb))
            {   // the up-to-date ids file has
                // already been read into memory
                close(fd);
                fd = -1;
                if (rebuild_ids_file_on_dob_change())
                    continue;
                m_ids_transact_ts = m_transact_id;
                vdebug("Up-to-date ids are already in memory\n");
                return;
            }

            vdebug("Loading IDs file\n");
            clear_ids();

            m_shmem_ids_size = sb.st_size;

            if (!m_shmem_ids_size)
            {
                close(fd);
                fd = -1;
                vwarning("File %s is empty, rebuilding it", filename.c_str());
                create_ids_file();
                continue;
            }
#if defined(__APPLE__)
            if ((m_shmem_ids = mmap(NULL, m_shmem_ids_size, PROT_READ,
                                    MAP_PRIVATE, fd, 0)) ==
                MAP_FAILED)
                verror("mmap failed on file %s: %s", filename.c_str(),
                       strerror(errno));
#else
            if ((m_shmem_ids = mmap(NULL, m_shmem_ids_size, PROT_READ,
                                    MAP_PRIVATE | MAP_POPULATE, fd, 0)) ==
                MAP_FAILED)
                verror("mmap failed on file %s: %s", filename.c_str(),
                       strerror(errno));
#endif            

            close(fd);
            fd = -1;

            if (m_shmem_ids_size < sizeof(int) + sizeof(m_dob_ts.tv_sec) +
                                       sizeof(m_dob_ts.tv_nsec) ||
                (m_shmem_ids_size - sizeof(int) - sizeof(m_dob_ts.tv_sec) -
                 sizeof(m_dob_ts.tv_nsec)) %
                    sizeof(unsigned) ||
                *(int *)m_shmem_ids != IDS_SIGNATURE)
            {
                vwarning("Invalid format of %s file, rebuilding it",
                         filename.c_str());
                create_ids_file();
                continue;
            }
            memcpy(&m_dob_ts.tv_sec, (char *)m_shmem_ids + sizeof(int),
                   sizeof(m_dob_ts.tv_sec));
            memcpy(&m_dob_ts.tv_nsec,
                   (char *)m_shmem_ids + sizeof(int) + sizeof(m_dob_ts.tv_sec),
                   sizeof(m_dob_ts.tv_nsec));

            if (rebuild_ids_file_on_dob_change())
                continue;

            m_ids = (unsigned *)((char *)m_shmem_ids + sizeof(int) +
                                 sizeof(m_dob_ts.tv_sec) +
                                 sizeof(m_dob_ts.tv_nsec));
            m_num_ids = (m_shmem_ids_size - sizeof(int) -
                         sizeof(m_dob_ts.tv_sec) - sizeof(m_dob_ts.tv_nsec)) /
                        sizeof(unsigned);
            m_ids_ts = FileStamp(sb);
            m_ids_transact_ts = m_transact_id;

            for (uint64_t i = 0; i < m_num_ids; ++i)
                m_id2idx[m_ids[i]] = i;

            break;
        }
    }
    catch (...)
    {
        if (fd != -1)
            close(fd);
        clear_ids();
        throw;
    }
}

void EMRDb::create_ids_file() {
    vdebug("Creating IDs file\n");
    string filename = ids_filename();
    int lock_fd = acquire_writer_lock(filename);
    BufferedFile bf;

    try
    {
        Name2Track::iterator itrack = m_tracks.find(DOB_TRACKNAME);

        if (itrack == m_tracks.end())
            verror("Cannot retrieve ids: '%s' track is missing", DOB_TRACKNAME);

        if (get_db_idx(itrack->second.db_id) != 0)
            verror("Cannot retrieve ids: '%s' track is not in the global space", DOB_TRACKNAME);

        EMRTrack *dob = track(DOB_TRACKNAME);
        const struct timespec &timestamp = dob->timestamp();
        vector<unsigned> ids;
        dob->ids(ids);

        // renamed into place: other sessions have the current file mapped to their memory
        if (bf.open(filename.c_str(), "w", false, true))
            verror("Failed to open file %s: %s", filename.c_str(), strerror(errno));

        bf.write(&IDS_SIGNATURE, sizeof(IDS_SIGNATURE));
        bf.write(&timestamp.tv_sec, sizeof(timestamp.tv_sec));
        bf.write(&timestamp.tv_nsec, sizeof(timestamp.tv_nsec));
        bf.write(ids.data(), sizeof(unsigned) * ids.size());

        if (bf.error())
            verror("Failed to write file %s: %s", filename.c_str(), strerror(errno));
        if (bf.close())
            verror("Failed to commit file %s: %s", filename.c_str(), strerror(errno));
    }
    catch (...)
    {
        bf.discard();
        release_writer_lock(lock_fd);
        throw;
    }
    release_writer_lock(lock_fd);
}

bool EMRDb::rebuild_ids_file_on_dob_change() {
    struct stat fs;

    if (stat((m_rootdirs[0] + "/" + DOB_TRACKNAME + TRACK_FILE_EXT).c_str(), &fs) == -1) {
        if (errno == ENOENT){
            verror("Failed to retrieve ids: '%s' track is missing", DOB_TRACKNAME);
        }
        verror("Failed to stat '%s' track: %s", DOB_TRACKNAME, strerror(errno));
    }

    if (m_dob_ts != get_file_mtime(fs)){
        // remove an outdated version of dob track from the memory
        // (it is there if the session has already accessed dob track in the
        // past)
        Name2Track::iterator itrack = m_tracks.find(DOB_TRACKNAME);
        if (itrack != m_tracks.end() && itrack->second.track &&
            FileStamp(fs) != itrack->second.track->stamp()){
            unload(itrack->second);
        }

        vdebug("'%s' track had been updated, rebuilding %s file\n",
               DOB_TRACKNAME, ids_filename().c_str());
        create_ids_file();
        return true;
    }
    return false;
}

int EMRDb::get_db_idx(const string& db_id) {
    
    vector<string>::iterator itr = std::find(m_rootdirs.begin(), m_rootdirs.end(), db_id);

    if (itr != m_rootdirs.cend()) {
        return distance(m_rootdirs.begin(), itr);
    }

    return -1;
    
}

void EMRDb::add_db(vector<string> &dbs, const string &db_id) {

    int idx = get_db_idx(db_id);

    // A db that is not connected has no place in a cascade, and its -1 would sort to
    // the front. clear() drops a db from every cascade when it is disconnected, so
    // this should not come up - state it rather than rely on that.
    if (idx == -1) {
        return;
    }

    vector<string>::iterator itr = dbs.begin();

    for (; itr != dbs.end(); ++itr) {
        if (*itr == db_id) {
            return;
        }
        if (get_db_idx(*itr) > idx) {
            break;
        }
    }

    dbs.insert(itr, db_id);
}

// Helper to acquire a persistent lock file for writing.
//
// Order of the locks, for sessions not to wait for each other forever: the attributes files (.attrs)
// of the dbs, then their track lists (.naryn), the list of logical tracks, .ids. Locks of the same
// kind are taken by the order of the paths, which, unlike the priority of the dbs, is the same in
// all the sessions. The lock of entries.yaml is never held together with another one.
//
// The lock of a track list protects the track files of the db as well: they are created, replaced,
// moved and removed under it. In the global db the list of logical tracks is locked together with it: a
// logical track is created while its source and its name are checked, and a source does not disappear
// from under it. In the other dbs it is locked, by a shared lock, for a track that gets a new name.
//
// Reentrancy matters here, and not for style reasons: fcntl locks are per (process, file), not
// per fd, and closing ANY fd on a locked file drops every lock the process holds on it. So a
// nested acquire/release of the same path - load_track() holds the track list lock and calls
// load_track_list(), which on a missing or corrupt list calls create_track_list_file(), which
// locks the same path - would silently release the outer lock at the inner release, leaving the
// rest of the outer critical section unprotected. We therefore hand the nested caller -1
// ("someone above you already holds this") and let release_writer_lock ignore it; every call
// site already treats -1 as "nothing to release".
int EMRDb::acquire_writer_lock(const string &base_filename, bool shared) {
    string lock_path = base_filename + ".lock";

    if (m_held_lock_paths.find(lock_path) != m_held_lock_paths.end()) {
        return -1; // already held further up this call stack
    }

    // 0666 here lands as 0660 in practice: Naryn's ctor sets umask(07), so the lock file gets the
    // same group-writable mode as every other file naryn writes. That is deliberate - anyone with
    // write access to the db already has to be in its group, so no extra widening is warranted.
    int fd = open(lock_path.c_str(), O_RDWR | O_CREAT, 0666);
    if (fd == -1 && shared) {
        fd = open(lock_path.c_str(), O_RDONLY, 0);
        if (fd == -1 && (errno == ENOENT || errno == EACCES))
            return -1;
    }
    if (fd == -1) {
         verror("Failed to open lock file %s: %s", lock_path.c_str(), strerror(errno));
    }

    struct flock fl;
    memset(&fl, 0, sizeof(fl));
    fl.l_type = shared ? F_RDLCK : F_WRLCK;

    // Repeated attempts, and not F_SETLKW: it would miss a Ctrl-C that comes just before it, and NFS might
    // grant it long after the lock is released.
    int retv;
    int err;
    int attempt = 0;
    while (1) {
        retv = fcntl(fd, F_SETLK, &fl);
        err = errno;
        if (retv != -1 || (err != EACCES && err != EAGAIN && err != EINTR) || Naryn::is_interrupted())
            break;
        FileUtils::wait_for_lock(attempt++);
    }

    if (retv == -1) {
        close(fd);
        check_interrupt();
        verror("Failed to lock %s: %s", lock_path.c_str(), strerror(err));
    }

    m_held_lock_paths.insert(lock_path);
    m_held_lock_fds[fd] = lock_path;
    return fd;
}

void EMRDb::release_writer_lock(int fd) {
    if (fd == -1) {
        return; // nested acquire: the outer holder owns the lock and will release it
    }

    auto ifd = m_held_lock_fds.find(fd);
    if (ifd != m_held_lock_fds.end()) {
        m_held_lock_paths.erase(ifd->second);
        m_held_lock_fds.erase(ifd);
    }
    close(fd); // Closing fd releases the fcntl lock automatically

}

EMRDb::WriterLocks::WriterLocks(EMRDb &db, const vector<string> &filenames, const string &shared_filename) : m_db(db) {
    try {
        for (const auto &filename : filenames)
            m_fds.push_back(db.acquire_writer_lock(filename));
        if (!shared_filename.empty())
            m_fds.push_back(db.acquire_writer_lock(shared_filename, true));
    }
    catch (...) {
        release();
        throw;
    }
}

void EMRDb::WriterLocks::release() {
    while (!m_fds.empty()) {
        int fd = m_fds.back();
        m_fds.pop_back();
        m_db.release_writer_lock(fd);
    }
}

unique_ptr<EMRDb::WriterLocks> EMRDb::lock_tracks(const set<string> &db_ids, bool with_attrs, bool new_name) {
    vector<string> filenames;
    string shared_filename;

    if (with_attrs) {
        for (const auto &db_id : db_ids)
            filenames.push_back(tracks_attrs_filename(db_id));
    }
    for (const auto &db_id : db_ids)
        filenames.push_back(track_list_filename(db_id));
    if (db_ids.count(m_rootdirs[0]))
        filenames.push_back(logical_tracks_filename());
    else if (new_name)
        shared_filename = logical_tracks_filename();

    unique_ptr<WriterLocks> locks(new WriterLocks(*this, filenames, shared_filename));

    for (const auto &db_id : db_ids) {
        reread_track_lists(db_id);
        if (with_attrs) {
            m_tracks_attrs_ts[db_id] = FileStamp();
            load_tracks_attrs(db_id);
        }
    }
    if (!shared_filename.empty())
        load_logical_tracks(true);
    return locks;
}

void EMRDb::reread_track_lists(const string &db_id) {
    load_track_list(db_id, NULL, true);
    if (db_id == m_rootdirs[0])
        load_logical_tracks(true);
}

void EMRDb::check_dob_change(const string &track) {
    if (track == DOB_TRACKNAME && Naryn::is_nested())
        verror("Track %s cannot be changed while a query is running", DOB_TRACKNAME);
}

bool EMRDb::check_track_write(const string &track, const string &db_id, bool override) {
    check_dob_change(track);

    const TrackInfo *info = track_info(track);

    // Rewriting a track in its own db needs override, same as shadowing one from another db.
    if (info && info->db_id == db_id && !override)
        verror("Track %s already exists, see override argument", track.c_str());

    if (info && info->db_id != db_id) {
        if (!override)
            verror("Track %s already exists in db %s, see override argument", track.c_str(), info->db_id.c_str());

        // Do not allow writing a track with the same name to a db dir with lower priority. This
        // will only confuse the user.
        if (get_db_idx(info->db_id) > get_db_idx(db_id))
            verror("Can not write track to %s the same track already exists in %s. This kind of write has no effect.", db_id.c_str(), info->db_id.c_str());
    }

    // Two such tracks cannot be told apart: some functions would use the one and some the other. A track of
    // an older version that has the name of a logical track can still be rewritten.
    if (logical_track_exists(track) && !(info && info->db_id == db_id))
        verror("Track %s already exists as a logical track", track.c_str());

    if (info && track == DOB_TRACKNAME && get_db_idx(db_id) != 0)
        verror("Can not override %s track", DOB_TRACKNAME);

    check_track_name(track);

    // A stray file with no track registered for it: still refuse to clobber it silently,
    // but override is an explicit "rewrite this track", so let it through.
    if (!override && !access(track_filename(db_id, track).c_str(), F_OK))
        verror("File %s already exists", track_filename(db_id, track).c_str());

    return info && info->db_id != db_id;
}

void EMRDb::write_track(const string &track, const string &db_id, bool categorical, EMRTrackData<float> &data, bool override) {
    string filename = track_filename(db_id, track);
    unique_ptr<WriterLocks> locks;
    bool has_overlap = false;

    // Rewriting in place really writes this file, unlike shadowing a track from another db, so
    // honour "read-only" the way emr_track.rm/mv/addto do. Nothing below would stop it: read-only is
    // a mode on the track file, and rename(2) does not consult the target's mode, only the
    // directory's.
    if (access(filename.c_str(), F_OK) == 0 && access(filename.c_str(), W_OK) != 0)
        verror("Cannot override track %s: it is read-only.", track.c_str());

    // Staged and renamed into place, so a concurrent reader sees either the complete previous track
    // or the complete new one - never a partial or absent file.
    FileUtils::atomic_write(filename.c_str(), [&](const char *path) {
        EMRTrack::serialize(path, categorical ? EMRTrack::IS_CATEGORICAL : 0, data);

        // Only now: writing the data may take long. Other sessions may have changed the tracks since
        // the caller checked them.
        locks = lock_tracks({db_id}, false, true);
        has_overlap = check_track_write(track, db_id, override);
        // a new track does not get the variables that an earlier one left behind
        if (access(filename.c_str(), F_OK) && errno == ENOENT)
            remove_vars(db_id, track);
    });

    if (has_overlap)
        unload_track(track.c_str(), true, true);
    load_track(track.c_str(), db_id);
}

static const char *VARS_EXTS[] = {".var", ".pyvar"}; // variables of R and of Python

void EMRDb::remove_vars(const string &dir, const string &track) {
    for (const char *ext : VARS_EXTS)
        FileUtils::remove_dir((dir + "/." + track + ext).c_str());
}

void EMRDb::change_var(const string &track, const string &var, const char *filename) {
    const bool is_logical = logical_track_exists(track);
    if (!is_logical && !track_exists(track))
        verror("Track %s does not exist", track.c_str());

    const string track_dir = is_logical ? logical_tracks_dir() : track_info(track)->db_id;
    WriterLocks locks(*this, {is_logical ? logical_tracks_filename() : track_list_filename(track_dir)});

    if (is_logical)
        load_logical_tracks();
    else
        load_track_list(track_dir, NULL);
    if (is_logical ? !logical_track_exists(track) : !track_exists(track) || track_info(track)->db_id != track_dir)
        verror("Track %s was moved or removed by another session", track.c_str());

    const string dir = track_dir + "/." + track + VARS_EXTS[0];
    const string var_filename = dir + "/" + var;

    if (filename) {
        if (mkdir(dir.c_str(), 0777) == -1 && errno != EEXIST)
            verror("Failed to create directory %s: %s", dir.c_str(), strerror(errno));
        if (rename(filename, var_filename.c_str()) == -1)
            verror("Failed to write file %s: %s", var_filename.c_str(), strerror(errno));
    } else {
        if (unlink(var_filename.c_str()) == -1) {
            if (errno == ENOENT)
                verror("Track variable %s does not exist", var.c_str());
            verror("Failed to remove file %s: %s", var_filename.c_str(), strerror(errno));
        }
        rmdir(dir.c_str()); // fails if there are other variables
    }
}

void EMRDb::move_vars(const string &src_dir, const string &src_track, const string &tgt_dir, const string &tgt_track) {
    vector<pair<string, string>> moved;

    try {
        for (const char *ext : VARS_EXTS) {
            string src = src_dir + "/." + src_track + ext;
            string tgt = tgt_dir + "/." + tgt_track + ext;
            FileUtils::move_dir(src.c_str(), tgt.c_str());
            moved.emplace_back(src, tgt);
        }
    } catch (...) {
        for (const auto &src_tgt : moved)
            FileUtils::move_dir(src_tgt.second.c_str(), src_tgt.first.c_str());
        throw;
    }
}

void EMRDb::validate_rootdirs(const vector<string>& rootdirs){
    struct stat fs;
    int fd1 = -1;
    int fd2 = -1;
    for (auto db : rootdirs){
        // make sure that the directory has read and search permissions        
        try {
            if ((fd1 = open(db.c_str(), O_RDONLY, 0)) == -1) {
                verror("Opening directory %s failed: %s", db.c_str(), strerror(errno));
            }
            if (stat(db.c_str(), &fs)){
                verror("Failed to stat directory %s: %s", db.c_str(),
                       strerror(errno));
            }
            if (!S_ISDIR(fs.st_mode)){
                verror("%s is not a directory", db.c_str());
            }
            if (!(fs.st_mode & S_IXUSR)){
                verror("%s is not searchable ('x' permissions)", db.c_str());
            }
        } catch (...) {
            if (fd1 != -1) {
                close(fd1);
            }
            throw;
        }

        // make sure that .naryn file has read permissions
        string filename = track_list_filename(db);
        try {
            if (access(filename.c_str(), F_OK) == 0){
                if ((fd2 = open(filename.c_str(), O_RDONLY, 0)) == -1) {
                    verror("Opening file %s failed: %s", filename.c_str(),
                        strerror(errno));
                }
            }            
        } catch (...) {
            if (fd2 != -1) {
                close(fd2);
            }
            throw;
        }
    }
}

void EMRDb::init(const vector<string>& rootdirs, const vector<bool>& dirs_load_on_demand, const bool& do_reload) {

    vdebug("EMRDb::init()\n");

    validate_rootdirs(rootdirs);

    ++m_transact_id;

    // if changed the global db - clear logical tracks
    if (m_rootdirs.size() > 0 && rootdirs.size() > 0 && m_rootdirs[0] != rootdirs[0]){
        clear_logical_tracks();
    }

    vector<string> current_rootdirs = m_rootdirs;
    vector<string> new_rootdirs = rootdirs;
    vector<string> dirs_keep;

    sort(new_rootdirs.begin(), new_rootdirs.end());
    sort(current_rootdirs.begin(), current_rootdirs.end());

    // find dbs to keep (do not unload)
    set_intersection(
        new_rootdirs.begin(),
        new_rootdirs.end(),
        current_rootdirs.begin(),
        current_rootdirs.end(),
        back_inserter(dirs_keep));

    for (auto db_id = m_rootdirs.begin(); db_id != m_rootdirs.end(); db_id++)
    {
        // if we don't need the db any more
        if (count(dirs_keep.begin(), dirs_keep.end(), *db_id) == 0){

            clear(*db_id);

            // current global db
            if (get_db_idx(*db_id) == 0){
                clear_ids_subset(true);
            }
        }
    }

    m_rootdirs = rootdirs;
    m_load_on_demand = dirs_load_on_demand;

    // TrackInfo::dbs follows the order of the previous connection => have it built again by
    // loading all the track lists
    for (auto &track : m_tracks) {
        track.second.dbs.clear();
    }
    m_track_list_ts.clear();

    if (do_reload) {
        reload();
    } else {
        refresh(true);
    }
}


void EMRDb::clear(string db_id) {
    //go over the tracks list, delete tracks from the relevant dir_idx
    for (auto itrack = m_tracks.begin(); itrack != m_tracks.end();) {
        if (itrack->second.db_id == db_id) {
            unload(itrack->second);
            itrack = m_tracks.erase(itrack);
        } else {
            // the db is going away, so it no longer shadows anything either
            vector<string> &dbs = itrack->second.dbs;
            vector<string>::iterator pos = std::find(dbs.begin(), dbs.end(), db_id);
            if (pos != dbs.end()) {
                dbs.erase(pos);
            }
            ++itrack;
        }
    }

    m_track_list_ts[db_id] = FileStamp();
    m_track_names[db_id].clear();
}

void EMRDb::refresh(bool force) {
    if (m_rootdirs[0].empty())
#ifdef RNARYN
        verror("Database was not loaded. Please call emr_db.connect.");
#else
        verror("Database was not loaded. Please call db_connect.");
#endif
    vdebug("EMRDb::refresh()\n");
    if (!Naryn::is_nested()) // otherwise the ids might change in the middle of a query
        ++m_transact_id;

    for (auto db_id = m_rootdirs.begin(); db_id != m_rootdirs.end(); db_id++) {
        load_track_list(*db_id, NULL, force);
    }

    load_logical_tracks();

    cache_tracks();
}

void EMRDb::reload() {
    if (m_rootdirs[0].empty())
#ifdef RNARYN
        verror("Database was not loaded. Please call emr_db.connect.");
#else
        verror("Database was not loaded. Please call db_connect.");
#endif

    vdebug("EMRDb::reload()\n");

    load_logical_tracks_from_disk(); // first: the attributes are looked up by track

    for (auto db_id = m_rootdirs.begin(); db_id != m_rootdirs.end(); db_id++){
        create_track_list_file(*db_id, NULL);
        create_tracks_attrs_file(*db_id);
    }

    refresh();
}

void EMRDb::create_track_list_file(string db_id, BufferedFile *_pbf) {
    DIR *dir = NULL;
    int lock_fd = -1;
    BufferedFile bf;
    BufferedFile *pbf = _pbf ? _pbf : &bf;

    vdebug("Rescanning %s dir to acquire list of tracks", db_id.c_str());

    if (!_pbf) {
        lock_fd = acquire_writer_lock(track_list_filename(db_id));
    }

    try {
        if (!_pbf) {
            vdebug("Opening %s track list for write", db_id.c_str());
            string filename = track_list_filename(db_id);
            if (pbf->open(filename.c_str(), "w", false, true)) {
                verror("Failed to open file %s: %s", filename.c_str(),
                       strerror(errno));
            }
        }

        // scan directory structure
        struct dirent *dirp;
        Name2Track track_list;
        char filename[PATH_MAX + 100];

        // db_id currently represents the db path
        dir = opendir(db_id.c_str());

        if (!dir){
            verror("Failed to open directory %s: %s", db_id.c_str(), strerror(errno));
        }

        while ((dirp = readdir(dir))) {
            struct stat fs;
            int len = strlen(dirp->d_name);

            snprintf(filename, sizeof(filename), "%s/%s", db_id.c_str(), dirp->d_name);

            // See the logical-tracks scan: a staging or NFS silly-rename entry can disappear
            // between readdir and stat. Not an error, just not something to index.
            if (stat(filename, &fs)){
                if (errno == ENOENT)
                    continue;
                verror("Failed to stat file %s: %s", filename, strerror(errno));
            }

            if (S_ISREG(fs.st_mode) && (uint64_t)len > TRACK_FILE_EXT.size() &&
                !strncmp(dirp->d_name + len - TRACK_FILE_EXT.size(),
                         TRACK_FILE_EXT.c_str(), TRACK_FILE_EXT.size())) {
                string track_name(dirp->d_name, 0, len - TRACK_FILE_EXT.size());
                track_list.emplace(
                    track_name,
                    TrackInfo(NULL, track_filename(db_id, track_name), get_file_mtime(fs), db_id));
            }

            check_interrupt();
        }

        closedir(dir);
        dir = NULL;

        // write the results into track list file
        update_track_list_file(track_list, db_id, *pbf);

        if (!_pbf && pbf->close())
            verror("Failed to commit file %s: %s",
                   track_list_filename(db_id).c_str(), strerror(errno));
    }
    catch (...) {
        if (dir){
            closedir(dir);
        }
        pbf->discard();
        if (lock_fd != -1) release_writer_lock(lock_fd);
        throw;
    }

    if (lock_fd != -1) release_writer_lock(lock_fd);
}

void EMRDb::update_track_list_file(const Name2Track &tracks, string db_id, BufferedFile &bf) {

    vdebug("Writing %ld %s tracks to track list file", tracks.size(), db_id.c_str());

    bf.seek(0, SEEK_SET); // rewind the file position
    bool in_dbs = false;

    for (const auto &name2track : tracks){

        auto pos = std::find(name2track.second.dbs.begin(), name2track.second.dbs.end(), db_id);

        in_dbs = pos != name2track.second.dbs.end();

        if (!((name2track.second.db_id == db_id) || in_dbs)){
            continue;
        }

        // TrackInfo::timestamp describes the copy in the db that owns the track. For a
        // shadowed copy that is another db's file, and writing it here would leave
        // load_track_list comparing this db's cached track against a foreign mtime.
        // Stat the local file instead.
        struct timespec timestamp = name2track.second.timestamp;

        if (in_dbs && name2track.second.db_id != db_id) {
            struct stat fs;

            if (!stat(track_filename(db_id, name2track.first).c_str(), &fs)) {
                timestamp = get_file_mtime(fs);
            }
        }

        if (bf.write(name2track.first.c_str(), name2track.first.size() + 1) !=
                name2track.first.size() + 1 ||
            (bf.write(&timestamp.tv_sec, sizeof(timestamp.tv_sec)) !=
             sizeof(timestamp.tv_sec)) ||
            (bf.write(&timestamp.tv_nsec, sizeof(timestamp.tv_nsec)) !=
             sizeof(timestamp.tv_nsec))){
                verror("Failed to write file %s: %s", bf.file_name().c_str(), strerror(errno));
        }
    }

    bf.truncate(); // file might be open for update and not just for write
}

void EMRDb::load_track_list(string db_id, BufferedFile *_pbf, bool force){

    Name2Track track_list;
    bool list_changed = true;

    while (1) {
        BufferedFile bf;
        BufferedFile *pbf = _pbf ? _pbf : &bf;
        string filename = track_list_filename(db_id);

        if (!_pbf){
            vdebug("Loading %s track list\n", db_id.c_str());
        }
            
        if (!_pbf && pbf->open(filename.c_str(), "r")) {
            if (errno != ENOENT){
                verror("Failed to open file %s: %s", filename.c_str(), strerror(errno));
            }

            create_track_list_file(db_id, NULL);
            continue;
        }

        pbf->seek(0, SEEK_SET); // rewind the file position

        struct stat fs;
        if (pbf->stat(&fs) == -1){
            verror("stat failed on file %s: %s", pbf->file_name().c_str(), strerror(errno));
        }

        // track list in memory is synced with the track list on disk
        if ((m_track_list_ts[db_id] == FileStamp(fs)) && !force) {
            vdebug("Up-to-date %s track list is already in memory", db_id.c_str());
            if (g_naryn->debug()) {
                int n = 0;
                for (auto track : m_track_names[db_id]) {
                    vdebug("%d. %s\n", n + 1, track.c_str());
                    if (++n >= 5) {
                        vdebug("(Only the first %d tracks are listed)\n", n);
                        break;
                    }
                }
            }
            return;
        }

        int c;
        int pos = 0;
        char track_name[PATH_MAX];

        while ((c = pbf->getc()) != EOF)
        {
            track_name[pos++] = c;

            if ((c && pos >= (int)sizeof(track_name)))
                break;

            if (!c)
            { // end of track name
                struct timespec timestamp;

                if (pbf->read(&timestamp.tv_sec, sizeof(timestamp.tv_sec)) !=
                        sizeof(timestamp.tv_sec) ||
                    pbf->read(&timestamp.tv_nsec, sizeof(timestamp.tv_nsec)) !=
                        sizeof(timestamp.tv_nsec))
                    break;

                if (!track_list
                         .emplace(
                             track_name,
                             TrackInfo(NULL,
                                       track_filename(db_id, track_name),
                                       timestamp, db_id)) 
                         .second)
                    break;

                pos = 0;
            }
        }

        if (pbf->error())
            verror("Failed to read file %s: %s", pbf->file_name().c_str(), strerror(errno));

        if (c != EOF){
            vwarning("Invalid format of file %s, rebuilding it", pbf->file_name().c_str());
            pbf->close(); // release the read lock
            create_track_list_file(db_id, _pbf);
            track_list.clear();
            continue;
        }

        list_changed = m_track_list_ts[db_id] != FileStamp(fs);
        m_track_list_ts[db_id] = FileStamp(fs);
        vdebug("Read %lu tracks", track_list.size());

        if (g_naryn->debug()) {

            int n = 0;
            for (auto track : track_list)
            {
                vdebug("%d. %s\n", n + 1, track.first.c_str());
                if (++n >= 5)
                {
                    vdebug("(Only the first %d tracks are listed)\n", n);
                    break;
                }
            }
        }
        break;
    }

    // A track list file states which tracks have a file in db_id, and nothing about
    // the other dbs. Which copy of a track wins is decided by db priority alone: the
    // copy in the last connected db. Loading one db's list must therefore never hand
    // a track over to a db of lower priority, and must carry over the cascade of
    // shadowed dbs kept in TrackInfo::dbs, which the file itself does not hold.
    int this_db_idx = get_db_idx(db_id);

    // tracks db_id has a file for, but that a db of higher priority owns
    unordered_set<string> shadowed;

    for (auto &fresh_track : track_list) {
        Name2Track::iterator itrack = m_tracks.find(fresh_track.first);

        if (itrack == m_tracks.end()){
            continue;
        }

        // db_id restating a track it already owns
        if (itrack->second.db_id == db_id){
            fresh_track.second.dbs = itrack->second.dbs;
            continue;
        }

        //Overriding mechanism
        if (fresh_track.first == DOB_TRACKNAME) {
            verror("Can not override patients.dob track");
        }

        // A db of higher priority owns the track and goes on owning it. Only record
        // that db_id holds a copy too, so that its track list file keeps the entry
        // and emr_track.dbs reports it.
        if (this_db_idx < get_db_idx(itrack->second.db_id)){
            add_db(itrack->second.dbs, db_id);
            shadowed.insert(fresh_track.first);
            continue;
        }

        // db_id has the higher priority => its copy overrides the one in memory
        vector<string>::iterator pos = std::find(m_track_names[itrack->second.db_id].begin(), 
                                                 m_track_names[itrack->second.db_id].end(), 
                                                 itrack->first);

        if (pos != m_track_names[itrack->second.db_id].end()){
            m_track_names[itrack->second.db_id].erase(pos);
        }

        //when coming to override, save the cascade of dbs
        //already overridden. Then, add the latest one.
        fresh_track.second.dbs = itrack->second.dbs;
        add_db(fresh_track.second.dbs, itrack->second.db_id);

        itrack->second.overridden = 1;
    }

    // db_id no longer has a file for these tracks => drop it from their cascade
    for (auto &track : m_tracks) {
        if (track.second.db_id == db_id || track.second.overridden){
            continue;
        }

        vector<string>::iterator pos = std::find(track.second.dbs.begin(), track.second.dbs.end(), db_id);

        if (pos != track.second.dbs.end() && track_list.find(track.first) == track_list.end()){
            track.second.dbs.erase(pos);
        }
    }

    // From this point no more errors => time to replace our old list of tracks
    // with the new one

    // Look for the common tracks that are already in the memory and are up to
    // date => preserve them
    int n = 0;
    for (auto &fresh_track : track_list)
    {
        Name2Track::iterator itrack = m_tracks.find(fresh_track.first);
        if (itrack != m_tracks.end() && itrack->second.track ){

            // same db and up-to-date. The file is checked as well: the time of a new one may be the same, or
            // earlier if it was written before the current one and waited for the lock.
            struct stat fs;
            if ((itrack->second.db_id == fresh_track.second.db_id) && 
                (itrack->second.track->timestamp() >= fresh_track.second.timestamp) &&
                (!list_changed || stat(fresh_track.second.filename.c_str(), &fs) == -1 || FileStamp(fs) == itrack->second.track->stamp())) {

                fresh_track.second.track = itrack->second.track;
                itrack->second.track = NULL;

            } if (n++ < 5){
                vdebug("Keep track %s in memory", fresh_track.first.c_str());
            }
        }
    }
    if (n > 5)
        vdebug("%d tracks kept in memory (only first 5 listed)", n);

    // the dbs that hold a copy of a track that db_id owned and no longer has
    set<string> next_owners;

    // Clear the old tracks
    for (auto itrack = m_tracks.begin(); itrack != m_tracks.end();)
    {   //clear if relevant db, or if overridden
        if ((itrack->second.db_id == db_id) || itrack->second.overridden){
            if (track_list.find(itrack->first) == track_list.end())
                next_owners.insert(itrack->second.dbs.begin(), itrack->second.dbs.end());
            unload(itrack->second);
            itrack = m_tracks.erase(itrack);
        }
        else
            ++itrack;
    }
    m_track_names[db_id].clear();

    // Copy the new list of tracks
    m_track_names[db_id].reserve(track_list.size());
    for (const auto &track : track_list)
    {
        // m_tracks.insert() would be a no-op for a shadowed track anyway, since the db
        // that owns it already holds this key, so what this guard really controls is
        // m_track_names[db_id]. The asymmetry is deliberate: this db's track list file
        // does list the shadowed track, so emr_track.dbs reports it, while
        // emr_track.ls(db_id = this db) does not.
        if (shadowed.find(track.first) != shadowed.end()){
            continue;
        }
        m_tracks.insert(track);
        m_track_names[db_id].emplace_back(track.first);
    }

    // Their lists might have been loaded already, when db_id still owned the track
    for (const auto &next_owner : next_owners) {
        load_track_list(next_owner, NULL, true);
    }
}


void EMRDb::load_track(const char *track_name, const string& db_id){

    string filename = track_filename(db_id, track_name);
    
    vdebug("Adding track %s to DB\n", track_name);
    
    int lock_fd = acquire_writer_lock(track_list_filename(db_id));
    BufferedFile bf;

    try {
        // Forced, here and in unload_track: tracks missing from the memory are dropped from the file,
        // and its timestamp may miss a recent change
        load_track_list(db_id, NULL, true);

        Name2Track::iterator itrack = m_tracks.find(track_name);

        // TrackInfo is built from scratch below, so the cascade of dbs that also hold
        // a copy of this track has to be rebuilt with it. It cannot be copied from the
        // entry in memory: on an overriding write that entry has already been unloaded.
        // Read it off the filesystem instead - it is the only account that survives.
        // Losing it drops the track from those dbs' track list files and strands their
        // .nrtrack files, invisible to emr_track.exists but in the way of any rebuild.
        vector<string> dbs;
        int this_db_idx = get_db_idx(db_id);

        for (int i = 0; i < (int)m_rootdirs.size(); ++i) {
            if (i == this_db_idx ||
                access(track_filename(m_rootdirs[i], track_name).c_str(), F_OK) == -1) {
                continue;
            }

            if (i < this_db_idx) {
                add_db(dbs, m_rootdirs[i]);
            }
            else {
                // A db that outranks this one holds a file for the track without having it
                // registered - the stranded state this bookkeeping exists to avoid, and one
                // no caller catches, since they all test m_tracks rather than the disk.
                // Taking ownership here would bury that copy, so name it instead.
                vwarning("Track %s also exists in %s, which takes priority over %s, but is not listed there. That copy stays hidden until %s is reloaded.",
                         track_name, m_rootdirs[i].c_str(), db_id.c_str(), m_rootdirs[i].c_str());
            }
        }

        if (itrack != m_tracks.end()) {
            if (itrack->second.db_id != db_id) {
                // taking the track over from a db of lower priority
                auto &prev_names = m_track_names[itrack->second.db_id];
                auto prev_pos = std::find(prev_names.begin(), prev_names.end(), track_name);
                if (prev_pos != prev_names.end()) {
                    prev_names.erase(prev_pos);
                }
            }

            unload(itrack->second);
            m_tracks.erase(itrack);
        }

        // Check if it's already in track_names (maybe from reload?)
        auto &names = m_track_names[db_id];
        if (std::find(names.begin(), names.end(), track_name) == names.end()) {
            names.push_back(track_name);
        }

        EMRTrack *track = EMRTrack::unserialize(track_name, filename.c_str());
        itrack = m_tracks.find(track_name); // search again, load_track_list might
                                            // have loaded this track already
        
        if (itrack == m_tracks.end()){
            itrack = m_tracks.emplace(track_name, TrackInfo(track, filename.c_str(), track->timestamp(), db_id)).first;
        } else {      
            itrack->second = TrackInfo(track, filename.c_str(), track->timestamp(), db_id);
        }

        itrack->second.dbs = dbs;
            
        if (bf.open(track_list_filename(db_id).c_str(), "w", false, true)) {
             verror("Failed to open file %s: %s", track_list_filename(db_id).c_str(), strerror(errno));
        }
        update_track_list_file(m_tracks, db_id, bf);
        if (bf.close())
            verror("Failed to commit file %s: %s",
                   track_list_filename(db_id).c_str(), strerror(errno));
    }
    catch (...) {
        bf.discard();
        release_writer_lock(lock_fd);
        throw;
    }
    release_writer_lock(lock_fd);
}

void EMRDb::unload_track(const char *track_name, const bool& overridden, const bool& soft){
    
    Name2Track::iterator itrack = m_tracks.find(track_name);

    if (itrack == m_tracks.end())
        return;

    string db_id = itrack->second.db_id;
    vector<string> hidden_in; // the dbs that hold a copy of the track
    int lock_fd = -1;
    BufferedFile bf;

    if (!soft) {
        lock_fd = acquire_writer_lock(track_list_filename(db_id));
        try {
            load_track_list(db_id, NULL, true);
        } catch (...) {
            release_writer_lock(lock_fd);
            throw;
        }

        itrack = m_tracks.find(track_name);
        if (itrack == m_tracks.end()) {
             release_writer_lock(lock_fd);
             return;
        }
    }

    try {
        vector<string>::iterator itr = find(m_track_names[db_id].begin(), m_track_names[db_id].end(), track_name);

        if (itr != m_track_names[db_id].end()) {
            m_track_names[db_id].erase(itr);
            vdebug("Unloaded track %s from memory", track_name);
        }

        // If the track was overriding another track, the next refresh has to read the lists again to
        // find the overridden one. They are touched for sessions of older versions, where the user may
        // write to them.
        if ((itrack->second.dbs.size() > 0) || overridden) {
            for (const auto &rootdir : m_rootdirs) {
                m_track_list_ts[rootdir] = FileStamp();
                utimensat(AT_FDCWD, track_list_filename(rootdir).c_str(), NULL, 0);
            }
        }

        hidden_in = itrack->second.dbs;
        unload(itrack->second);
        m_tracks.erase(track_name);

        if (!soft) {
            if (bf.open(track_list_filename(db_id).c_str(), "w", false, true)) {
                 verror("Failed to open file %s: %s", track_list_filename(db_id).c_str(), strerror(errno));
            }
            update_track_list_file(m_tracks, db_id, bf);
            if (bf.close())
                verror("Failed to commit file %s: %s",
                       track_list_filename(db_id).c_str(), strerror(errno));
        }
    }
    catch (...) {
        bf.discard();
        if (lock_fd != -1) release_writer_lock(lock_fd);
        throw;
    }

    if (lock_fd != -1) release_writer_lock(lock_fd);

    // a call that is nested in a query does not refresh the db
    if (!soft && Naryn::is_nested()) {
        for (const string &hidden_db_id : hidden_in)
            load_track_list(hidden_db_id, NULL, true);
    }
}

EMRDb::Track2Attrs EMRDb::get_tracks_attrs(const vector<string> &tracks, vector<string> &attrs) {
    Track2Attrs res;
    
    vector<bool> tracks_attrs_loaded(m_rootdirs.size());

    string db_id; 
    int db_idx;

    for (const auto &trackname : tracks) {
        Name2Track::iterator itrack = m_tracks.find(trackname);

        if (itrack == m_tracks.end()) {
            Name2LogicalTrack::iterator itrackLogical = m_logical_tracks.find(trackname);
            if (itrackLogical == m_logical_tracks.end()) {
                verror("Track %s does not exist", trackname.c_str());
            }           
            db_id = m_rootdirs[0]; // logical tracks are allowed only on the global db
            db_idx = 0;
        } else {
            db_id = itrack->second.db_id;
            db_idx = get_db_idx(db_id);
        }

        if (!tracks_attrs_loaded[db_idx]) {
            load_tracks_attrs(db_id);
            tracks_attrs_loaded[db_idx] = true;
        }

        auto itrack2attrs = m_track2attrs[db_id].find(trackname);
        if (itrack2attrs != m_track2attrs[db_id].end()) {
            if (attrs.empty()){
                res.emplace(trackname, itrack2attrs->second);
            } else {
                Track2Attrs::iterator ires_track2attrs = res.end();
                for (const auto &attr : attrs) {
                    auto iattr = itrack2attrs->second.find(attr);
                    if (iattr != itrack2attrs->second.end()) {
                        if (ires_track2attrs == res.end()){
                            ires_track2attrs = res.emplace(trackname, TrackAttrs()).first;
                        }
                        ires_track2attrs->second.emplace(iattr->first, iattr->second);
                    }
                }
            }
        }
    }
    return res;
}

void EMRDb::set_tracks_attrs(const vector<string> &tracks, const vector<string> &attrs,
                             const vector<string> *vals) {
    // the db of a track and its attributes file
    auto attrs_file = [this](const string &track) -> pair<string, string> {
        if (const TrackInfo *info = track_info(track))
            return {info->db_id, track_attrs_filename(info->db_id, track)};
        if (!logical_track_exists(track))
            verror("Track %s does not exist", track.c_str());
        return {m_rootdirs[0], logical_track_attrs_filename(track)}; // logical tracks are allowed only on the global db
    };

    vector<pair<string, string>> files;
    set<string> db_ids;

    for (const auto &track : tracks) {
        files.push_back(attrs_file(track));
        db_ids.insert(files.back().first);
    }

    // Setting attributes is a read-modify-write of the per-track attrs files, and of the db's
    // aggregate .attrs cache that every reader is actually served from. All of it has to sit in
    // ONE critical section, and it has to be the aggregate's lock - a per-track lock would let
    // two setters on *different* tracks run concurrently, each rewrite the whole aggregate from
    // its own view, and the loser's attribute would vanish from every fresh session while its
    // per-track file still held the value. The nested acquire inside update_tracks_attrs_file
    // below sees we already hold it and no-ops.
    vector<string> lock_files;
    for (const auto &db_id : db_ids)
        lock_files.push_back(tracks_attrs_filename(db_id));
    WriterLocks locks(*this, lock_files);

    for (const auto &db_id : db_ids) {
        // Always re-read: the file's timestamp does not tell two writes apart if they are closer
        // than the resolution of the file system's clock.
        m_tracks_attrs_ts[db_id] = FileStamp();
        load_tracks_attrs(db_id);
        // Removing a track removes its attributes under this lock: do not bring them back
        reread_track_lists(db_id);
    }

    // All the tracks are checked before anything is written, so that a missing track leaves the
    // attributes of the others as they were. A track of the same name in another db is another track.
    for (size_t i = 0; i < tracks.size(); ++i) {
        if (attrs_file(tracks[i]) != files[i])
            verror("Track %s was moved or removed by another session", tracks[i].c_str());
    }

    for (size_t i = 0; i < tracks.size(); ++i) {
        const string &track = tracks[i];
        const string &db_id = files[i].first;
        TrackAttrs track_attrs = EMRTrack::load_attrs(track.c_str(), files[i].second.c_str());

        // before 2.7.6 the file of the track did not hold the attributes with an empty value
        for (const auto &attr : m_track2attrs[db_id][track]) {
            if (attr.second.empty())
                track_attrs.insert(attr);
        }

        if (vals)
            track_attrs[attrs[i]] = (*vals)[i];
        else
            track_attrs.erase(attrs[i]);

        save_track_attrs(db_id, track, files[i].second, track_attrs);
    }

    for (const auto &db_id : db_ids)
        update_tracks_attrs_file(db_id);
}

void EMRDb::save_track_attrs(const string &db_id, const string &track, const string &filename, const TrackAttrs &attrs) {
    EMRTrack::save_attrs(track.c_str(), filename.c_str(), attrs);

    if (attrs.empty())
        m_track2attrs[db_id].erase(track);
    else
        m_track2attrs[db_id][track] = attrs;
}

void EMRDb::remove_track_attrs(const string &db_id, const string &track) {
    save_track_attrs(db_id, track, track_attrs_filename(db_id, track), TrackAttrs());
    update_tracks_attrs_file(db_id);
}

void EMRDb::move_track_attrs(const string &src_db_id, const string &src_track, const string &tgt_db_id, const string &tgt_track) {
    const TrackAttrs attrs = m_track2attrs[src_db_id][src_track];

    save_track_attrs(tgt_db_id, tgt_track, track_attrs_filename(tgt_db_id, tgt_track), attrs);
    update_tracks_attrs_file(tgt_db_id);
    remove_track_attrs(src_db_id, src_track);
}

void EMRDb::load_tracks_attrs(string db_id)
{
    while (1)
    {
        BufferedFile bf;
        string filename = tracks_attrs_filename(db_id);

        if (bf.open(filename.c_str(), "r")){
            if (errno != ENOENT)
                verror("Failed to open file %s: %s", filename.c_str(),
                       strerror(errno));
            create_tracks_attrs_file(db_id);
            continue;
        }

        struct stat fs;
        if (bf.stat(&fs) == -1)
            verror("stat failed on file %s: %s", bf.file_name().c_str(),
                   strerror(errno));

        // tracks attributes in memory are synced with the attributes file on
        // disk
        if (m_tracks_attrs_ts[db_id] == FileStamp(fs))
        {
            vdebug("Up-to-date %s tracks attributes are already in memory", db_id.c_str());
            return;
        }

        m_track2attrs[db_id].clear();

        if (bf.file_size())
        {
            int c;
            string buf;
            string attr;
            uint32_t num_attrs;
            enum
            {
                TRACK,
                ATTR,
                VAL
            } token = TRACK;
            Track2Attrs::iterator itrack2attrs;

            while ((c = bf.getc()) != EOF)
            {
                if (c)
                    buf.push_back(c);

                if (!c)
                { // end of string
                    if (token == TRACK)
                    {
                        if (bf.read(&num_attrs, sizeof(num_attrs)) !=
                            sizeof(num_attrs))
                            break;
                        if (!num_attrs)
                            break;
                        itrack2attrs = m_track2attrs[db_id]
                                           .emplace(buf, TrackAttrs())
                                           .first;
                        token = ATTR;
                    }
                    else if (token == ATTR)
                    {
                        attr = buf;
                        token = VAL;
                    }
                    else
                    {
                        itrack2attrs->second.emplace(attr, buf);
                        --num_attrs;
                        token = num_attrs ? ATTR : TRACK;
                    }

                    buf.clear();
                }
            }

            if (bf.error())
                verror("Failed to read file %s: %s", bf.file_name().c_str(),
                       strerror(errno));

            if (c != EOF || token != TRACK || !buf.empty())
            {
                vwarning("Invalid format of file %s, rebuilding it",
                         bf.file_name().c_str());
                bf.close();
                create_tracks_attrs_file(db_id);
                continue;
            }
        }

        m_tracks_attrs_ts[db_id] = FileStamp(fs);
        vdebug("Read %lu tracks with attributes",
               m_track2attrs[db_id].size());
        break;
    }
}


void EMRDb::create_tracks_attrs_file(string db_id)
{
    int db_idx = get_db_idx(db_id);

    // Locked before the scan: an attribute set while it runs would be missing from its result
    int lock_fd = acquire_writer_lock(tracks_attrs_filename(db_id));

    try {
        // The same goes for the attributes of a track that this session has not read yet
        reread_track_lists(db_id);

        EMRProgressReporter progress;    
        if (db_idx == 0){ // logical tracks are allowed only on the global db
            progress.init(m_tracks.size() + m_logical_tracks.size(), 1);
        } else {
            progress.init(m_tracks.size(), 1);
        }
    
        m_track2attrs[db_id].clear();

        vdebug("Scanning tracks in %s space for attributes\n", db_id.c_str());

        for (const auto &name2track_info : m_tracks){

            const string &trackname = name2track_info.first;

            string filename = track_attrs_filename(db_id, trackname);
            EMRTrack::TrackAttrs attrs =
                EMRTrack::load_attrs(trackname.c_str(), filename.c_str());
            if (!attrs.empty())
                m_track2attrs[db_id].emplace(trackname, attrs);
            check_interrupt();
            progress.report(1);
        }

        if (db_idx == 0){
            for (const auto &name2track_info : m_logical_tracks){
                const string &trackname = name2track_info.first;
                string filename = logical_track_attrs_filename(trackname);
                EMRTrack::TrackAttrs attrs =
                    EMRTrack::load_attrs(trackname.c_str(), filename.c_str());
                if (!attrs.empty())
                    m_track2attrs[db_id].emplace(trackname, attrs);
                check_interrupt();
                progress.report(1);
            }
        }

        progress.report_last();

        vdebug("Found %lu tracks with attributes\n",
               m_track2attrs[db_id].size());
        update_tracks_attrs_file(db_id);
    }
    catch (...) {
        release_writer_lock(lock_fd);
        throw;
    }
    release_writer_lock(lock_fd);
}

void EMRDb::update_tracks_attrs_file(string db_id) {
    BufferedFile bf;
    string filename = tracks_attrs_filename(db_id);

    int lock_fd = acquire_writer_lock(filename);

    try {
        vdebug("Creating %s with attributes from %lu tracks", filename.c_str(), m_track2attrs[db_id].size());

        if (bf.open(filename.c_str(), "w", false, true)){
            verror("Failed to open file %s: %s", filename.c_str(), strerror(errno));
        }

        for (auto const &track2attr : m_track2attrs[db_id]) {
            if (track2attr.second.empty()) // not valid in the file
                continue;

            bf.write(track2attr.first.c_str(), track2attr.first.size() + 1); // track name
            
            uint32_t num_attrs = (uint32_t)track2attr.second.size(); // number of attributes

            bf.write(&num_attrs, sizeof(num_attrs));

            for (const auto &attr : track2attr.second) {
                bf.write(attr.first.c_str(), attr.first.size() + 1);   // attribute
                bf.write(attr.second.c_str(), attr.second.size() + 1); // value
            }
        }

        if (bf.error()){
            verror("Error while writing file %s: %s\n", bf.file_name().c_str(), strerror(errno));
        }
        if (bf.close())
            verror("Failed to commit file %s: %s", filename.c_str(), strerror(errno));
    }
    catch (...) {
        bf.discard();
        release_writer_lock(lock_fd);
        throw;
    }
    release_writer_lock(lock_fd);
}
