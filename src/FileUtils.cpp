#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <ftw.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include <string>
#include <vector>
#include <sys/stat.h>
#include <sys/types.h>

#include "FileUtils.h"
#include "TGLException.h"

struct FD {
    int fd{-1};
    ~FD() {
        if (fd != -1)
            close(fd);
    }
};

void FileUtils::copy_file(const char *src, const char *tgt) {
    FD srcfd;
    FD tgtfd;
    struct stat srcstat;

    if ((srcfd.fd = open(src, O_RDONLY, 0)) == -1)
        TGLError(errno, "Error opening file %s for reading: %s", src, strerror(errno));
    if (fstat(srcfd.fd, &srcstat) == -1)
        TGLError(errno, "Error trying to stat file %s: %s", src, strerror(errno));
    if ((tgtfd.fd = creat(tgt, srcstat.st_mode)) == -1)
        TGLError(errno, "Error opening file %s for writing: %s", tgt, strerror(errno));
    // tgt might have existed, and then creat keeps its mode
    if (fchmod(tgtfd.fd, srcstat.st_mode & 07777) == -1)
        TGLError(errno, "Error setting permissions of %s: %s", tgt, strerror(errno));

    std::vector<char> buf(1 << 20);
    ssize_t num_read;

    while ((num_read = read(srcfd.fd, buf.data(), buf.size()))) {
        if (num_read == -1) {
            if (errno == EINTR)
                continue;
            TGLError(errno, "Error reading file %s: %s", src, strerror(errno));
        }
        for (ssize_t pos = 0; pos < num_read;) {
            ssize_t num_written = write(tgtfd.fd, buf.data() + pos, num_read - pos);
            if (num_written != -1)
                pos += num_written;
            else if (errno != EINTR)
                TGLError(errno, "Error writing file %s: %s", tgt, strerror(errno));
        }
    }

    int fd = tgtfd.fd;
    tgtfd.fd = -1;
    if (close(fd) == -1)
        TGLError(errno, "Error writing file %s: %s", tgt, strerror(errno));
}

void FileUtils::move_file(const char *src, const char *tgt) {
    if (rename(src, tgt) == -1) {
        if (errno == EXDEV) {
            // tgt appears only when it is complete, and only then src is removed
            FileUtils::atomic_write(tgt, [src](const char *path) { FileUtils::copy_file(src, path); });
            if (unlink(src) == -1) {
                auto olderrno = errno;
                unlink(tgt);
                TGLError(olderrno, "Error removing file %s: %s", src, strerror(olderrno));
            }
        } else
            TGLError(errno, "Error moving file %s to %s: %s\n", src, tgt, strerror(errno));
    }
}

void FileUtils::remove_dir(const char *path) {
    // the contents of a directory come before it, and links are not followed
    auto remove_entry = [](const char *entry, const struct stat *, int, struct FTW *) { return remove(entry); };

    if (nftw(path, remove_entry, 16, FTW_DEPTH | FTW_PHYS) && errno != ENOENT)
        TGLError(errno, "Error removing directory %s: %s", path, strerror(errno));
}

// tgt must exist
static void copy_dir(const std::string &src, const std::string &tgt) {
    struct stat fs;
    std::vector<std::string> names;
    DIR *dir = opendir(src.c_str());

    if (!dir)
        TGLError(errno, "Error opening directory %s: %s", src.c_str(), strerror(errno));
    errno = 0;
    while (struct dirent *entry = readdir(dir)) {
        if (strcmp(entry->d_name, ".") && strcmp(entry->d_name, ".."))
            names.push_back(entry->d_name);
        errno = 0;
    }
    int err = errno;
    closedir(dir);
    if (err)
        TGLError(err, "Error reading directory %s: %s", src.c_str(), strerror(err));

    for (const auto &name : names) {
        const std::string src_path = src + "/" + name;
        const std::string tgt_path = tgt + "/" + name;

        if (stat(src_path.c_str(), &fs) == -1)
            TGLError(errno, "Error trying to stat %s: %s", src_path.c_str(), strerror(errno));
        if (S_ISDIR(fs.st_mode)) {
            if (mkdir(tgt_path.c_str(), 0700) == -1)
                TGLError(errno, "Error creating directory %s: %s", tgt_path.c_str(), strerror(errno));
            copy_dir(src_path, tgt_path);
        } else
            FileUtils::copy_file(src_path.c_str(), tgt_path.c_str());
    }

    if (stat(src.c_str(), &fs) == -1 || chmod(tgt.c_str(), fs.st_mode & 07777) == -1)
        TGLError(errno, "Error setting permissions of %s: %s", tgt.c_str(), strerror(errno));
}

void FileUtils::move_dir(const char *src, const char *tgt) {
    if (access(src, F_OK) == -1 && errno == ENOENT)
        return;

    remove_dir(tgt);
    if (rename(src, tgt) != -1)
        return;
    if (errno != EXDEV)
        TGLError(errno, "Error moving directory %s to %s: %s", src, tgt, strerror(errno));

    // tgt appears only when it is complete, and only then src is removed
    std::string stage = std::string(tgt) + ".tmp.XXXXXX";
    if (!mkdtemp(&stage[0]))
        TGLError(errno, "Error creating a staging directory for %s: %s", tgt, strerror(errno));
    try {
        copy_dir(src, stage);
        if (rename(stage.c_str(), tgt) == -1)
            TGLError(errno, "Error moving directory %s to %s: %s", stage.c_str(), tgt, strerror(errno));
    } catch (...) {
        remove_dir(stage.c_str());
        throw;
    }
    remove_dir(src);
}

void FileUtils::wait_for_lock(int attempt) {
    usleep(attempt < 7 ? 2000 << attempt : 200000);
}

void FileUtils::atomic_write(const char *tgt, const std::function<void(const char *)> &writer) {
    // The staging file sits next to the target, so the rename below stays inside one filesystem.
    std::string stage = std::string(tgt) + ".tmp.XXXXXX";
    int fd = mkstemp(&stage[0]);

    if (fd == -1)
        TGLError(errno, "Error creating a staging file for %s: %s", tgt, strerror(errno));
    close(fd);

    // mkstemp creates the file 0600 and writer() only truncates it, so the mode has to be set
    // here: the target's own mode if it has one, and whatever the umask calls for otherwise.
    struct stat tgtstat;
    mode_t mode;

    if (stat(tgt, &tgtstat) != -1)
        mode = tgtstat.st_mode & 07777;
    else {
        mode_t mask = umask(0);
        umask(mask);
        mode = 0666 & ~mask;
    }

    if (chmod(stage.c_str(), mode) == -1) {
        auto olderrno = errno;
        unlink(stage.c_str());
        TGLError(olderrno, "Error setting permissions of %s: %s", stage.c_str(), strerror(olderrno));
    }

    try {
        writer(stage.c_str());
        FileUtils::move_file(stage.c_str(), tgt);
    } catch (...) {
        unlink(stage.c_str());
        throw;
    }
}
