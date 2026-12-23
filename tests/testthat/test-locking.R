# Guards for the 2.7.0 locking holes. Readers take no lock and rely on every write being
# committed by a rename, so most of the failure modes here need two processes inside the same
# few microseconds and are not reachable from a test. These two are.

fresh_db <- function(name) {
    db <- file.path(tempdir(), name)
    unlink(db, recursive = TRUE)
    dir.create(db)
    emr_db.connect(db)
    df <- data.frame(id = 1, time = 1, value = 1)
    emr_track.import("ta", space = "global", categorical = FALSE, src = df)
    emr_track.import("tb", space = "global", categorical = FALSE, src = df)
    db
}

# Runs an expression in a forked process. NULL if the process crashed, "timed out" if it did not end.
in_other_process <- function(expr, timeout = 30) {
    job <- parallel::mcparallel(expr)
    collect_process(job, timeout)
}

collect_process <- function(job, timeout = 30) {
    res <- parallel::mccollect(job, wait = FALSE, timeout = timeout)
    if (is.null(res)) {
        tools::pskill(job$pid, tools::SIGKILL)
        res <- list("timed out")
    }
    suppressWarnings(parallel::mccollect(job))
    res[[1]]
}

lock_file <- function(file) .Call("emr_lock_file", file, PACKAGE = "naryn")
unlock_file <- function(lock) .Call("emr_unlock_file", lock, PACKAGE = "naryn")
# A lock is held for as long as its file is open.
expect_no_locks <- function() {
    skip_if_not(dir.exists("/proc/self/fd"))
    files <- Sys.readlink(list.files("/proc/self/fd", full.names = TRUE))
    expect_equal(grep("\\.lock$", files, value = TRUE), character())
}

# Makes the writes of this process to a file of the db fail when they are committed: the temporary
# file it is staged to is a link to a device that is always full.
fail_commits <- function(file, env = parent.frame()) {
    skip_if_not(file.exists("/dev/full"))
    tmpfile <- paste(file, "tmp", Sys.info()[["nodename"]], Sys.getpid(), sep = ".")
    file.symlink("/dev/full", tmpfile)
    withr::defer(unlink(tmpfile), envir = env)
}

test_that("a failed commit raises instead of reporting success", {
    db <- fresh_db("lock_db_failed_commit")
    emr_track.logical.create("l0", "ta")

    # Every metadata write stages to a temporary file and commits it with a rename. Putting a
    # directory where the target belongs is the one way to fail that rename, and only that
    # rename, without root: staging still succeeds, and rename(2) refuses to replace a
    # directory. The file of a new logical track is written without being read first, which would
    # fail on the directory before the commit does.
    dir.create(file.path(db, "logical", "l1.ltrack"))

    expect_error(emr_track.logical.create("l1", "ta"), "Failed to commit")
    # The rename's errno, not whatever the cleanup unlink left behind.
    expect_error(emr_track.logical.create("l1", "ta"), "Is a directory")
    expect_equal(emr_track.logical.ls(), "l0")
})

test_that("a failed commit of the attributes raises and changes nothing", {
    db <- fresh_db("lock_db_failed_commit_attrs")
    emr_track.attr.set("ta", "a", "first")
    fail_commits(file.path(db, ".attrs"))
    expect_error(emr_track.attr.set("ta", "a", "second"), "Failed to commit .*/.attrs")
    expect_equal(in_other_process({
        emr_db.unload()
        emr_db.connect(db)
        emr_track.attr.get("ta", "a")
    }), "first")
})

test_that("a failed commit of the list of logical tracks raises and leaves the list as it was", {
    db <- fresh_db("lock_db_failed_commit_logical")
    emr_track.logical.create("l0", "ta")
    fail_commits(file.path(db, ".logical_tracks"))
    expect_error(emr_track.logical.create("l1", "ta"), "Failed to commit .*/.logical_tracks")
    expect_equal(emr_track.logical.ls(), "l0")
})

test_that("a write through a missing track list keeps its lock and rebuilds the list", {
    db <- fresh_db("lock_db_missing_list")

    # emr_track.import holds the track-list lock and then reaches create_track_list_file, which
    # asks for the same lock. That nested acquire used to open and close a second fd on the file,
    # and closing any fd drops every fcntl lock the process holds on it - so the rest of the
    # write ran unprotected. The nested acquire now no-ops instead.
    # The dropped lock is silent on its own, so this only asserts the path still works: it
    # catches a recursive acquire that blocks or fails outright, not the missing exclusion.
    unlink(file.path(db, ".naryn"))

    df <- data.frame(id = 2, time = 2, value = 2)
    emr_track.import("tc", space = "global", categorical = FALSE, src = df, override = TRUE)

    expect_true(file.exists(file.path(db, ".naryn")))
    expect_true(emr_track.exists("tc"))
    emr_db.reload()
    expect_true(all(c("ta", "tb", "tc") %in% emr_track.ls()))
})

# Concurrent writers. Each of the shared files - .logical_tracks, .attrs and entries.yaml - is
# rewritten as a whole, so a writer has to re-read it under the lock or it drops the changes that
# other sessions made since it last looked. `write(i)` runs in several processes at once; the
# database is then connected again, which reads the shared files and not the per-track ones.
writers <- if (nzchar(Sys.getenv("_R_CHECK_LIMIT_CORES_"))) 1:2 else 1:4
write_concurrently <- function(db, write) {
    res <- parallel::mclapply(writers, function(i) {
        write(i)
        TRUE
    }, mc.cores = length(writers))
    expect_equal(res, rep(list(TRUE), length(writers)))
    emr_db.unload()
    emr_db.connect(db)
}

test_that("logical tracks created one by one by concurrent sessions are all listed", {
    skip_on_cran()
    db <- fresh_db("lock_db_logical")
    write_concurrently(db, function(i) {
        for (j in 1:15) emr_track.logical.create(paste0("l", i, "_", j), "ta")
    })
    expect_setequal(emr_track.logical.ls(), outer(writers, 1:15, function(i, j) paste0("l", i, "_", j)))
})

test_that("logical tracks created and removed in batches by concurrent sessions stay consistent", {
    skip_on_cran()
    db <- fresh_db("lock_db_logical_batch")
    write_concurrently(db, function(i) {
        for (j in 1:8) {
            tracks <- paste0("l", i, "_", j, c("a", "b", "c"))
            emr_track.logical.create(tracks, rep("ta", 3), vector("list", 3))
            emr_track.logical.rm(tracks[2:3], force = TRUE)
        }
    })
    expect_setequal(emr_track.logical.ls(), outer(writers, 1:8, function(i, j) paste0("l", i, "_", j, "a")))
})

test_that("a batch of logical tracks that fails midway lists the tracks it created", {
    db <- fresh_db("lock_db_logical_failed_batch")
    expect_error(
        emr_track.logical.create(c("l1", "tb", "l2"), rep("ta", 3), vector("list", 3)),
        "already exists"
    )
    emr_db.unload()
    emr_db.connect(db)
    expect_equal(emr_track.logical.ls(), "l1")
})

test_that("attributes set and removed on several tracks by concurrent sessions are all kept", {
    skip_on_cran()
    db <- fresh_db("lock_db_attrs")
    df <- data.frame(id = 1, time = 1, value = 1)
    tracks <- outer(writers, 1:3, function(i, j) paste0("t", i, "_", j))
    for (track in tracks) {
        emr_track.import(track, space = "global", categorical = FALSE, src = df)
    }
    write_concurrently(db, function(i) {
        for (j in 1:15) {
            emr_track.attr.set(tracks[i, ], rep(paste0("a", j), 3), rep("v", 3))
            emr_track.attr.set(tracks[i, ], rep("tmp", 3), rep("v", 3))
            emr_track.attr.rm(tracks[i, ], "tmp")
        }
    })
    attrs <- emr_track.attr.export()
    expect_setequal(
        paste(attrs$track, attrs$attr),
        outer(c(tracks), paste0("a", 1:15), paste)
    )
})

test_that("setting attributes writes nothing when one of the tracks does not exist", {
    fresh_db("lock_db_attrs_missing_track")
    expect_error(
        emr_track.attr.set(c("ta", "no_such_track"), c("a", "a"), c("v", "v")),
        "Track no_such_track does not exist"
    )
    expect_equal(nrow(emr_track.attr.export()), 0)
})

test_that("entries set and removed by concurrent sessions are all kept", {
    skip_on_cran()
    db <- fresh_db("lock_db_entries")
    write_concurrently(db, function(i) {
        for (j in 1:25) {
            emr_entries.set(paste0("e", i, "_", j), j)
            emr_entries.set(paste0("tmp", i), j)
            emr_entries.rm(paste0("tmp", i))
        }
    })
    expect_setequal(emr_entries.ls(), outer(writers, 1:25, function(i, j) paste0("e", i, "_", j)))
})

test_that("rewriting the entries file replaces it and keeps its permissions and group", {
    db <- fresh_db("lock_db_entries_mode")
    entries_file <- file.path(db, "entries.yaml")
    emr_entries.set("a", 1)
    group <- utils::tail(strsplit(system("id -G", intern = TRUE), " ")[[1]], 1)
    system(paste("chgrp", group, entries_file))
    Sys.chmod(entries_file, "0664", use_umask = FALSE)
    old <- file(entries_file, "r")
    withr::defer(close(old))

    emr_entries.set("a", 2)

    # a reader that opened the file before the write still sees the whole of the old one
    expect_equal(yaml::yaml.load(readLines(old)), list(a = 1))
    expect_equal(yaml::read_yaml(entries_file), list(a = 2))
    expect_equal(format(file.info(entries_file)$mode), "664")
    expect_equal(as.character(file.info(entries_file)$gid), group)
})

test_that("rewriting the entries file through a link keeps the link", {
    db <- fresh_db("lock_db_entries_link")
    target <- withr::local_tempfile()
    writeLines("a: 1", target)
    file.symlink(target, file.path(db, "entries.yaml"))

    emr_entries.set("b", 2)

    expect_equal(yaml::read_yaml(target), list(a = 1, b = 2))
})

test_that("the value of an entry is evaluated before the entries are locked", {
    fresh_db("lock_db_entries_value")
    emr_entries.set("a", {
        expect_no_locks()
        emr_entries.set("b", 2)
        1
    })
    expect_equal(emr_entries.get_all(), list(b = 2, a = 1))
})

test_that("waiting for the lock of the entries can be interrupted", {
    skip_on_cran()
    db <- fresh_db("lock_db_entries_interrupt")
    lock <- lock_file(file.path(db, "entries.yaml"))
    withr::defer(unlock_file(lock))
    started <- withr::local_tempfile()

    job <- parallel::mcparallel(tryCatch(
        {
            file.create(started)
            emr_entries.set("a", 1)
        },
        interrupt = function(e) "interrupted"
    ))
    while (!file.exists(started)) Sys.sleep(0.1)
    Sys.sleep(1)
    tools::pskill(job$pid, tools::SIGINT)
    expect_equal(collect_process(job, timeout = 10), "interrupted")
})

test_that("a logical track whose file cannot be accessed stays in the list", {
    db <- fresh_db("lock_db_logical_no_access")
    emr_track.logical.create(c("l1", "l2", "l3"), rep("ta", 3), vector("list", 3))
    emr_track.attr.set("ta", "a", "v")
    logical_dir <- file.path(db, "logical")
    expect_equal(format(file.info(logical_dir)$mode), "770")
    Sys.chmod(logical_dir, "0600")
    withr::defer(Sys.chmod(logical_dir, "0770"))
    skip_if(file.exists(file.path(logical_dir, "l1.ltrack"))) # the user is root

    # the error is that of the track, and not of the update of the list that follows it
    expect_error(emr_track.logical.rm(c("l1", "l2"), force = TRUE), "Failed to remove file")
    expect_error(
        emr_track.logical.create(c("new", "l3"), rep("ta", 2), vector("list", 2)),
        "Failed to open file .*new.ltrack"
    )
    emr_db.unload()
    emr_db.connect(db)
    expect_setequal(emr_track.logical.ls(), c("l1", "l2", "l3"))
})

test_that("changing several logical tracks without a connected db is an error", {
    fresh_db("lock_db_logical_unloaded")
    emr_track.logical.create("l1", "ta")
    res <- in_other_process({
        emr_db.unload()
        c(
            tryCatch(emr_track.logical.rm(c("l1", "l2"), force = TRUE), error = conditionMessage),
            tryCatch(emr_track.logical.create(c("l3", "l4"), c("ta", "ta"), list(NULL, NULL)), error = conditionMessage)
        )
    })
    expect_length(res, 2)
    expect_match(res, "Database was not loaded")
})

test_that("logical tracks that are removed while they are read do not crash the session", {
    skip_on_cran()
    db <- fresh_db("lock_db_logical_vanish")
    write_concurrently(db, function(i) {
        for (j in 1:400) {
            try(emr_track.logical.create("same", "ta"), silent = TRUE)
            try(emr_track.logical.rm("same", force = TRUE), silent = TRUE)
        }
    })
    write_concurrently(db, function(i) {
        for (j in 1:300) {
            if (i %% 2) {
                emr_track.logical.create(paste0("l", i), "ta")
                emr_track.logical.rm(paste0("l", i), force = TRUE)
            } else {
                emr_db.reload()
            }
        }
    })
})

test_that("no lock is held when a warning is raised", {
    db <- fresh_db("lock_db_warning")
    emr_track.logical.create("l1", "ta")
    emr_track.attr.set("ta", "a", "v")
    expect_warning_no_locks <- function(expr, regexp) {
        warnings <- character()
        withCallingHandlers(expr, warning = function(w) {
            warnings <<- c(warnings, conditionMessage(w))
            expect_no_locks()
            invokeRestart("muffleWarning")
        })
        expect_match(warnings, regexp, all = FALSE)
    }
    corrupt <- function(file) writeBin(charToRaw("corrupt"), file.path(db, file))

    file.create(file.path(db, "logical", "bad.ltrack"))
    expect_warning_no_locks(emr_db.reload(), "Invalid format of file .*bad.ltrack")
    unlink(file.path(db, "logical", "bad.ltrack"))

    corrupt(".attrs")
    expect_warning_no_locks(emr_track.attr.set("tb", "b", "v"), "Invalid format of file .*/.attrs")
    corrupt(".logical_tracks")
    expect_warning_no_locks(
        .Call("update_logical_tracks_file", "l1", new.env(), PACKAGE = "naryn"),
        "Invalid format of file .*/.logical_tracks"
    )
    expect_equal(nrow(emr_track.attr.export()), 2)
    expect_equal(emr_track.logical.ls(), "l1")
})

test_that("a missing or corrupted list of logical tracks is rebuilt from their files", {
    db <- fresh_db("lock_db_logical_rebuild")
    list_file <- file.path(db, ".logical_tracks")
    emr_track.logical.create(c("l1", "l2"), c("ta", "ta"), list(NULL, NULL))
    content <- readBin(list_file, "raw", 1000)

    # neither what this session remembers nor an empty list
    unlink(c(list_file, file.path(db, "logical", "l2.ltrack")))
    expect_equal(emr_track.logical.ls(), "l1")
    for (corrupted in list(content[1:4], c(content, charToRaw("l3")), charToRaw("corrupted"))) {
        writeBin(corrupted, list_file)
        emr_db.unload()
        expect_warning(emr_db.connect(db), "Invalid format of file")
        expect_equal(emr_track.logical.ls(), "l1")
    }
})

test_that("connecting with do_reload keeps the attributes", {
    db <- fresh_db("lock_db_do_reload")
    emr_track.logical.create("l1", "ta")
    emr_track.attr.set(c("ta", "l1"), c("a", "a"), c("v", "v"))
    emr_db.unload()
    emr_db.connect(db, do_reload = TRUE)
    expect_setequal(emr_track.attr.export()$track, c("ta", "l1"))
})

test_that("a reload keeps the attributes of a track that is added while it runs", {
    skip_on_cran()
    db <- fresh_db("lock_db_reload_attrs")
    lock_file(file.path(db, ".attrs")) # released when the attribute is set
    job <- parallel::mcparallel({
        emr_db.reload()
        TRUE
    })
    Sys.sleep(1)
    emr_track.import("tc", space = "global", categorical = FALSE, src = data.frame(id = 1, time = 1, value = 1))
    emr_track.attr.set("tc", "a", "v")
    expect_true(collect_process(job))
    emr_db.unload()
    emr_db.connect(db)
    expect_equal(emr_track.attr.get("tc", "a"), "v")
})

test_that("records added to a track by concurrent sessions are all kept", {
    skip_on_cran()
    db <- fresh_db("lock_db_addto")
    write_concurrently(db, function(i) {
        for (j in 1:15) emr_track.addto("ta", data.frame(id = i + 1, time = j, value = j))
    })
    expect_equal(emr_track.info("ta")$num.vals, 1 + 15 * length(writers))
})

test_that("only one of the concurrent sessions creates a track", {
    skip_on_cran()
    db <- fresh_db("lock_db_create_once")
    created <- withr::local_tempdir()
    write_concurrently(db, function(i) {
        for (j in 1:20) {
            track <- paste0("t", j)
            df <- data.frame(id = 1, time = 1, value = i)
            res <- try(emr_track.import(track, space = "global", categorical = FALSE, src = df), silent = TRUE)
            if (!inherits(res, "try-error")) file.create(file.path(created, paste0(track, ".", i)))
        }
    })
    expect_setequal(list.files(created), paste0("t", 1:20, ".", sapply(paste0("t", 1:20), emr_track.unique)))
})

test_that("concurrent changes of the same tracks neither wait forever nor leave traces of removed tracks", {
    skip_on_cran()
    db1 <- fresh_db("lock_db_mix1")
    db2 <- fresh_db("lock_db_mix2")
    unlink(file.path(db2, c("ta.nrtrack", "tb.nrtrack", ".naryn")))
    df <- data.frame(id = 1, time = 1, value = 1)
    jobs <- lapply(writers, function(i) {
        parallel::mcparallel({
            dbs <- if (i %% 2) c(db1, db2) else c(db2, db1)
            emr_db.unload()
            emr_db.connect(dbs)
            for (j in 1:30) {
                track <- paste0("t", j %% 3)
                other <- paste0("t", (j + i) %% 3)
                try(emr_track.import(track, space = dbs[1 + j %% 2], categorical = FALSE, src = df), silent = TRUE)
                try(emr_track.attr.set(track, "a", "v"), silent = TRUE)
                try(emr_track.addto(track, data.frame(id = i, time = 1 + j, value = 1)), silent = TRUE)
                try(emr_track.mv(track, other, space = dbs[1 + i %% 2]), silent = TRUE)
                try(emr_track.rm(other, force = TRUE), silent = TRUE)
            }
            TRUE
        })
    })
    for (job in jobs) expect_true(collect_process(job, timeout = 120))

    for (db in c(db1, db2)) {
        emr_db.unload()
        emr_db.connect(db)
        expect_setequal(sprintf("%s.nrtrack", emr_track.ls()), list.files(db, "\\.nrtrack$"))
        attrs <- emr_track.attr.export()
        expect_true(all(attrs$track %in% emr_track.ls()))
        emr_db.reload()
        expect_equal(emr_track.attr.export(), attrs)
        files <- list.files(db, "^\\.t.*\\.attrs$", all.files = TRUE)
        expect_setequal(files, sprintf(".%s.attrs", attrs$track))
    }
})

test_that("a new track does not get the attributes of a removed or a renamed one", {
    fresh_db("lock_db_attrs_rm")
    df <- data.frame(id = 1, time = 1, value = 1)
    emr_track.logical.create(c("l1", "l2", "l3"), rep("tb", 3), vector("list", 3))
    tracks <- c("ta", "tb", "l1", "l2", "l3")
    emr_track.attr.set(tracks, rep("a", 5), c("ta", "tb", "l1", "l2", "l3"))
    emr_track.var.set("l2", "x", 1)

    emr_track.rm("ta", force = TRUE)
    emr_track.logical.rm("l1", force = TRUE)
    emr_track.mv("l2", "l4")
    emr_track.mv("tb", "tc") # l3 and l4 depend on it

    for (track in c("ta", "tb")) emr_track.import(track, space = "global", categorical = FALSE, src = df)
    for (track in c("l1", "l2")) emr_track.logical.create(track, "ta")

    attrs <- data.frame(track = c("l3", "l4", "tc"), attr = "a", value = c("l3", "l2", "tb"))
    expect_equal(emr_track.attr.export(), attrs)
    emr_db.reload()
    expect_equal(emr_track.attr.export(), attrs)
    expect_equal(emr_track.logical.info("l4")$source, "tc")
    expect_equal(emr_track.var.get("l4", "x"), 1)
})

test_that("a track is not moved to the name of an existing one", {
    fresh_db("lock_db_mv_exists")
    emr_track.logical.create(c("l1", "l2"), rep("ta", 2), vector("list", 2))
    expect_error(emr_track.mv("l1", "l2"), "Track l2 already exists")
    expect_error(emr_track.mv("l1", "tb"), "Track tb already exists")
    expect_error(emr_track.mv("tb", "l1"), "Track l1 already exists")
    expect_setequal(emr_track.ls(), c("ta", "tb", "l1", "l2"))
})

test_that("a track that cannot be moved raises the reason", {
    db1 <- fresh_db("lock_db_mv_error1")
    db2 <- fresh_db("lock_db_mv_error2")
    unlink(file.path(db2, c("ta.nrtrack", "tb.nrtrack")))
    emr_db.reload()
    emr_db.connect(c(db1, db2))
    dir.create(file.path(db2, "ta.nrtrack"))
    expect_error(emr_track.mv("ta", "ta", space = db2), "Error moving file .*: Is a directory")
})

test_that("the ids file is replaced, for the sessions that have it mapped to their memory", {
    db <- fresh_db("lock_db_ids")
    ids_file <- file.path(db, ".ids")
    import <- function(track, ids, override = FALSE) {
        df <- data.frame(id = ids, time = 1, value = 1)
        emr_track.import(track, space = "global", categorical = FALSE, src = df, override = override)
    }
    import("patients.dob", 1:3)
    import("t1", 1:3)
    old <- file.path(db, "old_ids")
    file.link(ids_file, old)
    content <- readBin(old, "raw", 1000)

    import("patients.dob", 1:5, override = TRUE)
    import("t2", 1:5)

    expect_equal(readBin(old, "raw", 1000), content)
    expect_equal(file.size(ids_file), length(content) + 2 * 4)
})

test_that("attributes with an empty value are kept", {
    db <- fresh_db("lock_db_attrs_empty")
    attrs_file <- file.path(db, ".ta.attrs")
    attrs <- data.frame(track = "ta", attr = c("b", "e"), value = c("v", ""))
    emr_track.attr.set("ta", "e", "")
    unlink(attrs_file) # versions before 2.7.6 did not write the attribute to it
    emr_track.attr.set("ta", "b", "v")
    expect_equal(emr_track.attr.export(), attrs)
    emr_db.reload()
    expect_equal(emr_track.attr.export(), attrs)

    # what these versions can read comes first
    expect_equal(
        readBin(attrs_file, "raw", 100),
        c(charToRaw("b"), as.raw(0), charToRaw("v"), as.raw(c(0, 0xff)), charToRaw("e"), as.raw(0), charToRaw("-"), as.raw(0))
    )

    emr_track.attr.rm("ta", "e")
    emr_db.reload()
    expect_equal(emr_track.attr.export(), attrs[1, ])
})

# Two dbs that are connected one over the other; "ta" and "tb" are in both of them
fresh_db_pair <- function(name) {
    dbs <- normalizePath(c(fresh_db(paste0(name, "1")), fresh_db(paste0(name, "2"))))
    emr_db.connect(dbs)
    dbs
}

import_track <- function(track, value = 1, categorical = TRUE, space = "global", ...) {
    df <- data.frame(id = seq_along(value), time = 1, value = value)
    emr_track.import(track, space = space, categorical = categorical, src = df, ...)
}

test_that("only one of the concurrent sessions creates a logical track", {
    skip_on_cran()
    db <- fresh_db("lock_db_logical_once")
    import_track("src", 1:2)
    lock <- lock_file(file.path(db, ".logical_tracks"))
    jobs <- lapply(1:4, function(i) {
        tracks <- if (i <= 2) "l" else c("m", "n")
        parallel::mcparallel(tryCatch(
            {
                values <- rep(list(1 + i %% 2), length(tracks))
                emr_track.logical.create(tracks, rep("src", length(tracks)), values)
                1 + i %% 2
            },
            error = conditionMessage
        ))
    })
    Sys.sleep(2) # they are waiting for the lock
    unlock_file(lock)
    res <- lapply(jobs, collect_process)

    emr_db.unload()
    emr_db.connect(db)
    for (pair in list(list(res[1:2], "l"), list(res[3:4], c("m", "n")))) {
        created <- purrr::map_lgl(pair[[1]], is.numeric)
        expect_equal(sum(created), 1)
        expect_match(pair[[1]][[which(!created)]], "already exists")
        for (track in pair[[2]]) expect_equal(emr_track.logical.info(track)$values, pair[[1]][[which(created)]])
    }
})

test_that("a logical track that cannot be listed leaves no file", {
    db <- fresh_db("lock_db_logical_no_file")
    fail_commits(file.path(db, ".logical_tracks"))
    expect_error(emr_track.logical.create("l1", "ta"), "Failed to commit")
    expect_equal(list.files(file.path(db, "logical")), character())
})

test_that("a session keeps working after a warning is turned into an error", {
    db <- fresh_db("lock_db_warning_error")
    import_track("patients.dob", rep(1, 9), categorical = FALSE)
    corrupt <- function(file) writeBin(charToRaw("corrupt"), file.path(db, file))
    raise <- list(
        function() {
            corrupt(".attrs")
            emr_track.attr.set("tb", "b", "v")
        },
        function() {
            corrupt(".logical_tracks")
            emr_track.logical.ls()
        },
        function() {
            withr::local_options(emr_warning.itr.no.filter.size = 5)
            emr_extract("ta", iterator = 1, stime = 1, etime = 9)
        },
        function() emr_extract("ta", iterator = 3e9, stime = 1, etime = 9), # a warning of R itself
        function() {
            emr_db.subset(data.frame(id = 1:4), 1, FALSE)
            emr_db.subset(data.frame(id = 1:5), 1, FALSE)
        }
    )
    state <- function() list(emr_extract("ta"), Sys.umask(), list.files("/proc/self/fd"))
    expected <- state()
    for (f in raise) {
        res <- in_other_process({
            as_error <- withr::with_options(list(warn = 2), tryCatch(f(), error = conditionMessage))
            res <- list(as_error, state())
            caught <- tryCatch(f(), warning = conditionMessage)
            c(res, caught, list(state()))
        })
        expect_length(res, 4)
        expect_match(res[[1]], res[[3]], fixed = TRUE)
        for (i in c(2, 4)) {
            expect_equal(res[[i]][[2]], expected[[2]])
            expect_equal(length(res[[i]][[3]]), length(res[[2]][[3]]))
            expect_true(all(res[[i]][[1]]$id %in% 1:9))
        }
    }
})

test_that("a warning is raised also when the call fails", {
    db <- fresh_db("lock_db_warning_and_error")
    writeBin(charToRaw("corrupt"), file.path(db, ".attrs"))
    expect_warning(expect_error(emr_track.attr.set(c("ta", "none"), c("a", "a"), c("", "")), "does not exist"), NA)
    fail_commits(file.path(db, ".ta.attrs"))
    expect_warning(expect_error(emr_track.attr.set("ta", "a", "v"), "Failed to write"), "Invalid format")
})

test_that("a query is not affected by changes that are made while it runs", {
    skip_on_cran()
    db <- fresh_db("lock_db_nested")
    n <- 3000
    old <- as.numeric(seq_len(n))
    import_track("src", old)
    emr_track.logical.create("l", "src", seq_len(n - 1))
    replace_src <- function() import_track("src", rep(7, n), override = TRUE)
    changes <- list(
        function() stopifnot(is.null(in_other_process(replace_src()))),
        replace_src,
        function() {
            emr_track.rm("src", force = TRUE)
            replace_src()
        },
        function() {
            replace_src()
            emr_db.reload()
        }
    )
    for (change in changes) {
        import_track("src", old, override = TRUE)
        res <- in_other_process({
            done <- FALSE
            f <- function(x) {
                if (!done) {
                    done <<- TRUE
                    change()
                    stopifnot(emr_track.exists("src"), !is.null(emr_track.info("src")))
                }
                x
            }
            during <- emr_extract("f(src)", iterator = "src", keepref = TRUE)[[4]]
            list(during, emr_extract("src", keepref = TRUE)$src)
        })
        expect_equal(res, list(old, rep(7, n)))
    }
})

test_that("a nested call sees the tracks and filters that it creates", {
    fresh_db("lock_db_nested_create")
    f <- function(x) {
        if (!emr_track.exists("new")) {
            import_track("new", 1:3)
            emr_track.logical.create("lnew", "new", 2)
            emr_track.attr.set("new", "a", "v")
            emr_filter.create("fnew", "lnew")
            withr::defer(emr_filter.rm("fnew"))
            stopifnot(
                identical(emr_extract("new", filter = "fnew")$id, 2L),
                identical(emr_track.attr.get("new", "a"), "v")
            )
        }
        x
    }
    expect_equal(emr_extract("f(ta)", iterator = "ta")[[4]], 1)
    expect_true(all(emr_track.exists(c("new", "lnew"))))
})

test_that("the db cannot be replaced by an expression of a query", {
    db <- fresh_db("lock_db_nested_connect")
    f <- function(x) emr_db.connect(db)
    g <- function(x) emr_db.unload()
    expect_true(in_other_process({
        res <- tryCatch(emr_extract("g(ta)", iterator = "ta"), error = conditionMessage)
        stopifnot(grepl("while a query is running", res), nrow(emr_extract("ta")) == 1)
        res <- tryCatch(emr_extract("f(ta)", iterator = "ta"), error = conditionMessage)
        grepl("while a query is running", res) && nrow(emr_extract("ta")) == 1
    }))
})

test_that("a logical track without its source is an error", {
    db <- fresh_db("lock_db_no_source")
    import_track("src", 1:2)
    emr_track.logical.create(c("l", "m"), c("src", "src"), list(1, NULL))
    unlink(file.path(db, "src.nrtrack"))
    emr_db.reload()
    expect_setequal(emr_track.logical.ls(), c("l", "m"))
    for (track in c("l", "m")) {
        calls <- list(
            function() emr_ids_coverage(track, "tb"),
            function() emr_track.ids(track),
            function() emr_db.subset(track, 1, FALSE),
            function() emr_extract("ta", iterator = track),
            function() emr_extract("ta", filter = track),
            function() emr_extract(track),
            function() emr_track.info(track)
        )
        for (f in calls) {
            expect_match(in_other_process(tryCatch(f(), error = conditionMessage)), "src")
        }
    }
    emr_track.logical.rm(c("l", "m"), force = TRUE)
    expect_equal(emr_track.logical.ls(), character())
})

test_that("a track is not removed or moved when it became the source of a logical track in the meantime", {
    skip_on_cran()
    db <- fresh_db("lock_db_new_dependent")
    emr_track.logical.create("l0", "ta")
    lock <- lock_file(file.path(db, ".attrs"))
    job <- parallel::mcparallel(tryCatch(emr_track.rm("ta", force = TRUE), error = conditionMessage))
    Sys.sleep(1)
    emr_track.logical.create("l1", "ta")
    unlock_file(lock)
    expect_match(suppressWarnings(collect_process(job)), "l1")
    expect_true(all(emr_track.exists(c("ta", "l0", "l1"))))

    lock <- lock_file(file.path(db, ".attrs"))
    job <- parallel::mcparallel(emr_track.mv("ta", "tc"))
    Sys.sleep(1)
    emr_track.logical.create("l2", "ta")
    unlock_file(lock)
    suppressWarnings(collect_process(job))
    for (track in c("l0", "l1", "l2")) expect_equal(emr_track.logical.info(track)$source, "tc")

    emr_track.rm("tc", force = TRUE)
    expect_equal(emr_track.ls(), "tb")
})

test_that("a logical track that fails to be moved stays as it was", {
    db <- fresh_db("lock_db_mv_logical")
    import_track("src", 1:2)
    emr_track.logical.create("l", "src", 2)
    emr_track.attr.set("l", "a", "v")
    emr_track.var.set("l", "x", 1)
    check <- function(track = "l") {
        for (i in 1:2) {
            expect_equal(emr_track.logical.ls(), track)
            expect_equal(emr_track.logical.info(track), list(source = "src", values = 2))
            expect_equal(emr_track.attr.get(track, "a"), "v")
            expect_equal(emr_track.var.get(track, "x"), 1)
            expect_equal(list.files(file.path(db, "logical"), "ltrack$"), paste0(track, ".ltrack"))
            emr_db.reload()
        }
    }
    expect_error(emr_track.mv("l", ".invalid"), "Invalid track name")
    check()
    dir.create(file.path(db, "logical", "m.ltrack"))
    expect_error(emr_track.mv("l", "m"), "Failed to commit")
    unlink(file.path(db, "logical", "m.ltrack"), recursive = TRUE)
    check()
    local({
        fail_commits(file.path(db, ".logical_tracks"))
        expect_error(emr_track.mv("l", "m"), "Failed to commit")
    })
    check()
    expect_error(emr_track.mv("l", "l"), "already exists")
    check()
    emr_track.mv("l", "m")
    check("m")
})

test_that("the source of logical tracks is not moved out of the global db", {
    dbs <- fresh_db_pair("lock_db_mv_source")
    import_track("src", 1:2)
    emr_track.logical.create("l", "src", 2)
    expect_error(emr_track.mv("src", "src", space = dbs[2]), "source of logical tracks")
    expect_equal(emr_track.current_db("src"), dbs[1], ignore_attr = TRUE)
    expect_equal(emr_extract("l")$l, 2)
    emr_track.mv("src", "src2")
    expect_equal(emr_track.logical.info("l"), list(source = "src2", values = 2))
    emr_track.mv("ta", "ta_moved", space = dbs[2])
})

test_that("a track that cannot be written completely does not replace the existing one", {
    skip_on_cran()
    skip_on_os("windows")
    db <- fresh_db("lock_db_full_disk")
    script <- withr::local_tempfile(fileext = ".R")
    writeLines(c(
        "a <- commandArgs(TRUE)",
        "library(naryn, lib.loc = a[1])",
        "emr_db.connect(a[2])",
        "df <- data.frame(id = 2, time = 1:300, value = 1)",
        "cat(tryCatch(emr_track.addto('ta', df), error = conditionMessage))"
    ), script)
    withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = ":"))
    lib <- dirname(getNamespaceInfo("naryn", "path"))
    # files of more than 1 Kb cannot be written
    cmd <- paste("trap '' XFSZ; ulimit -f 1; exec", file.path(R.home("bin"), "Rscript"), script, lib, db)
    out <- system2("bash", c("-c", shQuote(cmd)), stdout = TRUE, stderr = TRUE)
    expect_match(paste(out, collapse = "\n"), "Failed to write a track file")
    emr_db.unload()
    emr_db.connect(db)
    expect_equal(emr_extract("ta")$id, 1)
    expect_equal(list.files(db, "tmp"), character())
})

test_that("a track is moved to another file system", {
    skip_if_not(file.access("/dev/shm", 2) == 0)
    db1 <- fresh_db("lock_db_mv_fs")
    db2 <- withr::local_tempdir(tmpdir = "/dev/shm")
    emr_db.connect(c(db1, db2))
    import_track("t", 1:1000)
    file <- file.path(db1, "t.nrtrack")
    Sys.chmod(file, "0640", use_umask = FALSE)
    content <- readBin(file, "raw", 1e6)
    # nothing is left behind when it fails
    dir.create(file.path(db2, "t.nrtrack"))
    expect_error(emr_track.mv("t", "t", space = db2), "Is a directory")
    expect_equal(readBin(file, "raw", 1e6), content)
    expect_equal(list.files(db2, "tmp"), character())
    unlink(file.path(db2, "t.nrtrack"), recursive = TRUE)

    emr_track.mv("t", "t", space = db2)
    expect_false(file.exists(file))
    expect_equal(readBin(file.path(db2, "t.nrtrack"), "raw", 1e6), content)
    expect_equal(format(file.info(file.path(db2, "t.nrtrack"))$mode), "640")
    expect_equal(emr_extract("t")$t, 1:1000)
    emr_db.connect(db1)
})

test_that("attributes are not set on the track of another db when the track is removed in the meantime", {
    skip_on_cran()
    dbs <- fresh_db_pair("lock_db_attrs_db")
    lock <- lock_file(file.path(dbs[2], ".attrs"))
    job <- parallel::mcparallel(tryCatch(
        emr_track.attr.set(c("tb", "ta"), c("a", "a"), c("v", "v")),
        error = conditionMessage
    ))
    Sys.sleep(1)
    emr_track.rm("ta", force = TRUE) # takes the lock, and releases it when it is done
    unlock_file(lock)
    expect_match(suppressWarnings(collect_process(job)), "ta")
    expect_equal(nrow(emr_track.attr.export()), 0)
    expect_false(file.exists(file.path(dbs[2], ".ta.attrs")))
})

test_that("waiting for a lock of the db can be interrupted", {
    skip_on_cran()
    db <- fresh_db("lock_db_interrupt")
    for (file in c(".attrs", ".naryn", ".logical_tracks")) {
        lock <- lock_file(file.path(db, file))
        started <- withr::local_tempfile()
        job <- parallel::mcparallel({
            file.create(started)
            tryCatch(emr_track.rm("ta", force = TRUE), error = conditionMessage)
        })
        while (!file.exists(started)) Sys.sleep(0.1)
        Sys.sleep(1)
        tools::pskill(job$pid, tools::SIGINT)
        expect_equal(collect_process(job, timeout = 10), "Command interrupted!")
        unlock_file(lock)
    }
    emr_db.reload()
    expect_true(emr_track.exists("ta"))
})

test_that("a truncated file of a logical track is refused", {
    db <- fresh_db("lock_db_logical_truncated")
    import_track("src", 0:5)
    emr_track.logical.create(c("l", "m"), c("src", "src"), list(c(5, 3), NULL))
    file <- file.path(db, "logical", "l.ltrack")
    list_file <- file.path(db, ".logical_tracks")
    content <- readBin(file, "raw", 100)
    huge_count <- content
    huge_count[5:8] <- as.raw(c(255, 255, 255, 127))
    for (bad in list(content[1:12], content[1:10], content[1:6], content[1:2], huge_count)) {
        writeBin(bad, file)
        emr_db.unload()
        unlink(list_file)
        expect_warning(emr_db.connect(db), "Invalid format of file .*l.ltrack")
        expect_equal(emr_track.logical.ls(), "m")
    }
    writeBin(content, file)
    emr_db.reload()
    expect_equal(sort(emr_track.logical.info("l")$values), c(3, 5))

    # the same in the list
    list_content <- readBin(list_file, "raw", 1000)
    pos <- which(list_content == as.raw(2) & c(list_content[-1], as.raw(1)) == as.raw(0))[1]
    list_content[pos + 3] <- as.raw(127)
    writeBin(list_content, list_file)
    emr_db.unload()
    expect_warning(emr_db.connect(db), "Invalid format of file .*logical_tracks")
    expect_setequal(emr_track.logical.ls(), c("l", "m"))
})

test_that("a fraction that is not a number is refused", {
    fresh_db("lock_db_subset_nan")
    for (fraction in c(NaN, NA_real_, Inf, -Inf, 1.1, -0.1)) {
        res <- in_other_process(tryCatch(emr_db.subset("ta", fraction, FALSE), error = conditionMessage))
        expect_match(res, "Invalid value of fraction")
    }
})

test_that("a new track has no variables, and a track that is changed keeps them", {
    dbs <- fresh_db_pair("lock_db_leftover_vars")
    leftover <- function(track, db = dbs[1]) {
        for (dir in file.path(db, paste0(".", track, c(".var", ".pyvar")))) {
            dir.create(file.path(dir, "sub"), recursive = TRUE)
            saveRDS(1, file.path(dir, "old"))
        }
    }
    lapply(c("imported", "created", "moved"), leftover)
    lapply(c("imported", "source"), leftover, db = dbs[2])

    import_track("imported")
    emr_track.create("created", "global", FALSE, "ta")
    import_track("source")
    emr_track.var.set("source", "x", 1)
    emr_track.mv("source", "moved")

    expect_equal(emr_track.var.ls("imported"), character())
    expect_equal(emr_track.var.ls("created"), character())
    expect_equal(emr_track.var.ls("moved"), "x")
    expect_equal(list.files(dbs[1], "pyvar$", all.files = TRUE), character())

    emr_track.var.set("imported", "x", 1)
    import_track("imported", 1:2, override = TRUE)
    expect_equal(emr_track.var.ls("imported"), "x")
    emr_track.create("imported", "global", TRUE, "imported", override = TRUE)
    expect_equal(emr_track.var.ls("imported"), "x")
    emr_track.addto("imported", data.frame(id = 3, time = 1, value = 1))
    expect_equal(emr_track.var.get("imported", "x"), 1)

    # a track that hides the one of another db is a new one, and leaves the variables of the other
    import_track("imported", 1:3, space = dbs[2], override = TRUE)
    expect_equal(emr_track.var.ls("imported"), character())
    emr_track.rm("imported", force = TRUE)
    expect_equal(emr_track.var.ls("imported"), "x")

    # documented: the variables of a logical track may be kept for a new one of the same name
    emr_track.logical.create("l", "ta")
    emr_track.var.set("l", "x", 1)
    emr_track.logical.rm("l", force = TRUE, rm_vars = FALSE)
    emr_track.logical.create("l", "ta")
    expect_equal(emr_track.var.ls("l"), "x")
})

test_that("the path of a db may end with a slash", {
    dbs <- fresh_db_pair("lock_db_slash")
    import_track("t1")
    for (i in 1:2) {
        slash <- paste0(dbs[i], "/")
        expect_gt(length(emr_track.ls(db_id = dbs[i])), 0)
        expect_equal(emr_track.ls(db_id = slash), emr_track.ls(db_id = dbs[i]))
        for (tracks in list("t1", "tb", c("t1", "tb"))) {
            expect_equal(emr_track.exists(tracks, slash), emr_track.exists(tracks, dbs[i]))
        }
    }
    expect_false(expect_no_warning(emr_track.exists("t1", "no such db")))
})

test_that("a logical track is created in a db of an older version that has no directory for them", {
    db <- fresh_db("lock_db_no_logical_dir")
    unlink(file.path(db, "logical"), recursive = TRUE)
    emr_track.logical.create("l", "ta")
    expect_equal(emr_track.logical.ls(), "l")
    expect_equal(format(file.info(file.path(db, "logical"))$mode), "770")
})

test_that("a name that is in use is not given to another track", {
    dbs <- fresh_db_pair("lock_db_names")
    emr_track.logical.create("l", "ta")
    expect_error(import_track("l"), "already exists as a logical track")
    expect_error(import_track("l", override = TRUE), "already exists as a logical track")
    expect_error(emr_track.create("l", "global", FALSE, "ta", override = TRUE), "already exists as a logical track")
    expect_error(import_track("l", space = dbs[2]), "already exists as a logical track")
    expect_error(import_track("l", space = dbs[2], override = TRUE), "already exists as a logical track")
    expect_error(emr_track.create("l", dbs[2], FALSE, "ta", override = TRUE), "already exists as a logical track")
    expect_error(emr_track.mv("tb", "l"), "already exists")
    expect_equal(emr_track.logical.info("l")$source, "ta")
    expect_false(file.exists(file.path(dbs[2], "l.nrtrack")))

    # a pair that an older version has created: the logical track can be renamed, and then both can be used
    file.copy(file.path(dbs[2], "ta.nrtrack"), file.path(dbs[2], "l.nrtrack"))
    emr_db.reload()
    import_track("l", 1:3, space = dbs[2], override = TRUE)
    emr_track.mv("l", "l2")
    expect_equal(emr_track.logical.ls(), "l2")
    expect_equal(emr_extract("l")$l, 1:3)
    emr_track.rm("l", force = TRUE)

    # "tb" of the first db is hidden by the one of the second
    file <- file.path(dbs[1], "tb.nrtrack")
    content <- readBin(file, "raw", 1000)
    import_track("t", 1:5)
    expect_error(emr_track.mv("t", "tb"), "Track tb already exists in db")
    expect_error(emr_track.mv("tb", "tb", space = dbs[1]), "Track tb already exists in db")
    expect_equal(readBin(file, "raw", 1000), content)
    expect_equal(emr_extract("t")$t, 1:5)
})

test_that("a refused connection inside a query leaves the session connected as it was", {
    dbs <- fresh_db_pair("lock_db_refused_connect")
    f <- function(x) {
        try(emr_db.connect(dbs[1]), silent = TRUE)
        x
    }
    expect_equal(emr_extract("f(ta)", iterator = "ta")[[4]], 1)
    expect_equal(emr_db.ls(), dbs)
    expect_equal(nrow(emr_extract("ta")), 1)
    import_track("new", space = dbs[2])

    # but a connection that fails when there is no query leaves no db
    expect_error(emr_db.connect(dbs, load_on_demand = c(NA, TRUE), do_reload = NA_character_))
    expect_null(emr_db.ls())
    expect_error(emr_extract("ta"), "not set")
})

test_that("moving a track without attributes writes a valid file of attributes", {
    db <- fresh_db("lock_db_mv_no_attrs")
    emr_track.logical.create("l", "ta")
    expect_no_warning(emr_track.mv("l", "m"))
    expect_no_warning(emr_track.mv("ta", "tc"))
    expect_equal(emr_track.logical.info("m")$source, "tc")
    expect_equal(file.size(file.path(db, ".attrs")), 0)
})

# Runs `change` in another session as soon as a C++ function has returned to the R code that called it
after_emr_call <- function(func, change, env = parent.frame()) {
    call <- .emr_call
    done <- FALSE
    testthat::local_mocked_bindings(.emr_call = function(name, ...) {
        res <- call(name, ...)
        if (name == func && !done) {
            done <<- TRUE
            stopifnot(is.null(in_other_process(change())))
        }
        res
    }, .package = "naryn", .env = env)
}

test_that("the variables of a track follow it, and are not mixed with those of a new track of its name", {
    skip_on_cran()
    create <- list(
        physical = function() import_track("x", 1:3),
        logical = function() emr_track.logical.create("x", "ta")
    )
    for (type in names(create)) {
        change <- function() {
            create[[type]]()
            emr_track.var.set("x", "v", "new")
            NULL
        }
        rm_func <- if (type == "logical") "emr_remove_logical" else "emr_track_rm"
        for (func in c("emr_track_mv", rm_func)) {
            fresh_db("lock_db_vars_race")
            create[[type]]()
            emr_track.var.set("x", "v", "old")
            local({
                after_emr_call(func, change)
                if (func == "emr_track_mv") {
                    emr_track.mv("x", "y")
                    expect_equal(emr_track.var.get("y", "v"), "old")
                } else {
                    emr_track.rm("x", force = TRUE)
                }
            })
            expect_equal(emr_track.var.get("x", "v"), "new")
        }
    }
})

test_that("the variables of a track that cannot be moved with it stay", {
    skip_if_not(file.access("/dev/shm", 2) == 0)
    skip_if(Sys.info()[["effective_user"]] == "root")
    db1 <- fresh_db("lock_db_vars_mv")
    db2 <- withr::local_tempdir(tmpdir = "/dev/shm")
    emr_db.connect(c(db1, db2))
    import_track("t", 1:5)
    emr_track.var.set("t", "v1", 1)
    emr_track.var.set("t", "v2", 2)
    dir.create(file.path(db1, ".t.pyvar"))
    writeLines("py", file.path(db1, ".t.pyvar", "p"))
    files <- function() list.files(c(db1, db2), "^[.]t[.]|^t[.]", all.files = TRUE)
    before <- files()

    file <- file.path(db1, ".t.pyvar", "p")
    Sys.chmod(file, "000")
    expect_error(emr_track.mv("t", "t", space = db2), "Permission denied")
    Sys.chmod(file, "600")
    dir.create(file.path(db2, "t.nrtrack"))
    expect_error(emr_track.mv("t", "t", space = db2), "Is a directory")
    unlink(file.path(db2, "t.nrtrack"), recursive = TRUE)
    expect_equal(files(), before)
    expect_equal(emr_track.dbs("t"), c(t = normalizePath(db1)))
    expect_equal(c(emr_track.var.get("t", "v1"), emr_track.var.get("t", "v2")), 1:2)

    emr_track.mv("t", "t2", space = db2)
    expect_equal(c(emr_track.var.get("t2", "v1"), emr_track.var.get("t2", "v2")), 1:2)
    expect_equal(readLines(file.path(db2, ".t2.pyvar", "p")), "py")
    expect_equal(files(), character())
    emr_db.connect(db1)
})

test_that("logical tracks stay when a track that hides their source is removed or renamed", {
    dbs <- fresh_db_pair("lock_db_hidden_source")
    import_track("src", c(7, 7, 8))
    emr_track.logical.create("l", "src", 7)
    emr_track.attr.set("l", "a", "v")
    emr_track.var.set("l", "x", 1)
    changes <- list(
        function() emr_track.rm("src", force = TRUE),
        function() emr_track.rm(c("src", "tb"), force = TRUE),
        function() {
            emr_track.mv("src", "own")
            expect_equal(emr_extract("own")$own, 9)
        }
    )
    for (change in changes) {
        import_track("src", 9, space = dbs[2], override = TRUE)
        change()
        expect_equal(emr_track.dbs("src"), c(src = dbs[1]))
        expect_equal(emr_track.logical.info("l"), list(source = "src", values = 7))
        expect_equal(emr_extract("l")$id, 1:2)
        expect_equal(emr_track.attr.get("l", "a"), "v")
        expect_equal(emr_track.var.get("l", "x"), 1)
    }
    emr_track.rm("src", force = TRUE)
    expect_equal(emr_track.logical.ls(), character())
    expect_equal(list.files(file.path(dbs[1], "logical"), "l", all.files = TRUE), character())
})

test_that("a new track does not replace a file that is not in the list of tracks", {
    db <- fresh_db("lock_db_unlisted")
    file <- file.path(db, "t.nrtrack")
    unlisted <- function() file.copy(file.path(db, "ta.nrtrack"), file, overwrite = TRUE)
    unlisted()
    content <- readBin(file, "raw", 1e4)
    expect_error(emr_track.create("t", "global", FALSE, "tb * 5"), "already exists")
    expect_error(import_track("t", 1:3), "already exists")
    # also when it appears during the scan
    unlink(file)
    f <- function(x) {
        unlisted()
        x
    }
    expect_error(emr_track.create("t", "global", FALSE, "f(tb)"), "already exists")
    expect_equal(readBin(file, "raw", 1e4), content)
    emr_track.create("t", "global", FALSE, "tb * 5", override = TRUE)
    expect_equal(emr_extract("t")$t, 5)
})

test_that("the type of the source of a new logical track is read from its file", {
    skip_on_cran()
    db <- fresh_db("lock_db_source_type")
    import_track("src", 1:2)
    invisible(emr_track.info("src")) # in memory now
    for (categorical in c(FALSE, TRUE)) {
        lock <- lock_file(file.path(db, ".logical_tracks"))
        job <- parallel::mcparallel(tryCatch(emr_track.logical.create("l", "src", 1), error = conditionMessage))
        Sys.sleep(1)
        import_file <- file.path(db, "src.nrtrack")
        # the type is changed by another db, as its file cannot be replaced through a locked list
        other <- file.path(tempdir(), "lock_db_source_type_other")
        in_other_process({
            fresh_db("lock_db_source_type_other")
            import_track("src", 1:2, categorical = categorical)
        })
        file.rename(file.path(other, "src.nrtrack"), import_file)
        unlock_file(lock)
        res <- collect_process(job)
        if (categorical) expect_null(res) else expect_match(res, "not categorical")
        expect_equal(emr_track.logical.ls(), if (categorical) "l" else character())
        invisible(emr_db.reload())
        invisible(emr_track.info("src"))
    }
})

test_that("a nested query does not change the values of the query that evaluates it", {
    fresh_db("lock_db_nested_values")
    n <- 2500 # more than one evaluation
    import_track("x", seq_len(n))
    emr_filter.create("low", "x", val = 3, operator = "<")
    withr::defer(emr_filter.rm("low"))
    withr::local_options(emr_multitasking = FALSE)
    scale <- 100
    nested <- function() {
        scale <- 2
        expect_equal(emr_extract("x * scale", filter = "low", iterator = "x", names = "v")$v, c(2, 4))
        expect_error(emr_extract("stop('failed', x)", filter = "low", iterator = "x"), "failed")
        # an error of R that jumps out of the C++ code
        makeActiveBinding("bad", function() stop("bad filter"), environment())
        expect_error(emr_extract("x", filter = "bad", iterator = "x"), "bad filter")
    }
    f <- function(v) {
        nested()
        v
    }
    res <- emr_extract(c("f(x) + x * scale", "EMR_TIME + x"), iterator = "x", names = c("a", "b"))
    expect_equal(res$a, seq_len(n) * 101)
    expect_equal(res$b, res$time + seq_len(n))
    res <- emr_extract("f(EMR_TIME) + EMR_TIME", iterator = "x", names = "a")
    expect_equal(res$a, 2 * res$time)
    expect_equal(nrow(emr_screen("f(x) > 0 & x > 10", iterator = "x")), n - 10)
})

test_that("a query that removes or moves a track finds the one that it hid", {
    dbs <- fresh_db_pair("lock_db_nested_hidden")
    for (change in list(
        function() emr_track.rm("x", force = TRUE),
        function() emr_track.rm(c("x", "tb"), force = TRUE),
        function() emr_track.mv("x", "x2")
    )) {
        import_track("x", 1, override = TRUE)
        import_track("tb", 1, space = dbs[2], override = TRUE)
        import_track("x", 2, space = dbs[2], override = TRUE)
        seen <- NULL
        f <- function(v) {
            if (is.null(seen)) {
                change()
                seen <<- emr_extract("x")$x
                emr_track.logical.create("l", "x", 1)
            }
            v
        }
        expect_equal(emr_extract("f(ta)", iterator = "ta")[[4]], 1)
        expect_equal(seen, 1)
        expect_equal(emr_track.logical.info("l")$source, "x")
        emr_track.rm(c("l", "x"), force = TRUE)
    }
})

test_that("patients.dob is not changed inside a query", {
    fresh_db("lock_db_nested_dob")
    import_track("patients.dob", c(0, 0, 0))
    changes <- list(
        function() import_track("patients.dob", rep(0, 4), override = TRUE),
        function() emr_track.addto("patients.dob", data.frame(id = 4, time = 1, value = 0)),
        function() emr_track.rm("patients.dob", force = TRUE),
        function() emr_track.mv("patients.dob", "dob")
    )
    for (change in changes) {
        res <- NULL
        f <- function(v) {
            res <<- tryCatch(change(), error = conditionMessage)
            v
        }
        emr_extract("f(ta)", iterator = "ta")
        expect_match(res, "patients.dob cannot be changed while a query is running")
        expect_equal(emr_extract("patients.dob")$id, 1:3)
    }
    changes[[1]]()
    import_track("t", 1:4)
    expect_equal(emr_extract("t", iterator = "t")$id, 1:4)
})

test_that("a wait for a lock does not begin after Ctrl-C", {
    skip_on_cran()
    db <- fresh_db("lock_db_early_interrupt")
    f <- function(x) {
        tools::pskill(Sys.getpid(), tools::SIGINT)
        emr_track.attr.set("tb", "a", "v")
        x
    }
    lock <- lock_file(file.path(db, ".attrs"))
    withr::defer(unlock_file(lock))
    job <- parallel::mcparallel(tryCatch(emr_extract("f(ta)", iterator = "ta"), error = conditionMessage))
    expect_match(suppressWarnings(collect_process(job, 10)), "interrupted")
})

test_that("emr_track.info of a logical track whose source is renamed in the meantime is an error", {
    skip_on_cran()
    fresh_db("lock_db_info_renamed")
    import_track("x", 1:3)
    emr_track.logical.create("l", "x", 1:2)
    x <- 1 # a variable of the name of the source
    res <- in_other_process({
        after_emr_call("emr_logical_track_info", function() {
            emr_track.mv("x", "y")
            NULL
        })
        tryCatch(emr_track.info("l"), error = conditionMessage)
    })
    expect_match(res, "Source track x of logical track l does not exist")
    expect_equal(emr_track.info("l")$num.vals, 2)
})

test_that("tracks are created, moved and removed when the global db cannot be written to", {
    skip_if(Sys.info()[["effective_user"]] == "root")
    dbs <- fresh_db_pair("lock_db_readonly_global")
    emr_track.logical.create("l", "ta")
    set_mode <- function(files, dir) {
        Sys.chmod(list.files(dbs[1], all.files = TRUE, full.names = TRUE, no.. = TRUE, include.dirs = FALSE), files)
        Sys.chmod(dbs[1], dir)
    }
    withr::defer(set_mode("755", "755"))
    for (with_lock in c(TRUE, FALSE)) {
        set_mode("755", "755")
        if (!with_lock) unlink(list.files(dbs[1], "\\.lock$", all.files = TRUE, full.names = TRUE))
        set_mode("555", "555")
        import_track("t", 1:3, space = dbs[2])
        import_track("ta", 1:3, space = dbs[2], override = TRUE)
        expect_error(import_track("l", 1:3, space = dbs[2], override = TRUE), "already exists as a logical track")
        emr_track.addto("t", data.frame(id = 4, time = 1, value = 4))
        emr_track.mv("t", "t2")
        expect_equal(emr_extract("t2")$t2, 1:4)
        emr_track.var.set("t2", "v", 1)
        emr_track.rm("t2", force = TRUE)
        emr_track.rm("ta", force = TRUE)
        import_track("ta", 1:3, space = dbs[2], override = TRUE)
        emr_track.rm("ta", force = TRUE)
        expect_equal(emr_extract("ta")$ta, 1)
        expect_error(import_track("t", 1), "Permission denied|cannot|Failed|Error")
    }
})

test_that("a change is seen also when the time of the file stays the same", {
    skip_on_cran()
    skip_if(Sys.which("touch") == "")
    db <- fresh_db("lock_db_same_time")
    import_track("src", 1:3)
    emr_track.logical.create("l1", "src", 1)
    emr_track.attr.set("src", "a", "1")
    # changes the db in another session, and gives the files back the times they had
    change <- function(expr, files) {
        times <- file.path(tempdir(), basename(files))
        for (i in seq_along(files)) system2("touch", c("-r", files[i], times[i]))
        expr <- substitute(expr)
        in_other_process({
            eval(expr)
            for (i in seq_along(files)) system2("touch", c("-r", times[i], files[i]))
        })
    }
    look <- function() {
        list(emr_track.ls(), emr_track.logical.ls(), emr_track.attr.get("src", "a"), emr_extract("src")$src)
    }
    expect_equal(look(), list(c("l1", "src", "ta", "tb"), "l1", "1", 1:3))
    change(emr_track.logical.create("l2", "src", 1), file.path(db, ".logical_tracks"))
    change(emr_track.attr.set("src", "a", "2"), file.path(db, ".attrs"))
    change(import_track("new", 1), file.path(db, ".naryn"))
    change(import_track("src", 4:6, override = TRUE), file.path(db, c("src.nrtrack", ".naryn")))
    expect_equal(look(), list(c("l1", "l2", "new", "src", "ta", "tb"), c("l1", "l2"), "2", 4:6))
})

test_that("a track is read again when its new file is older than the one before", {
    skip_on_cran()
    db <- fresh_db("lock_db_older_file")
    import_track("src", 1:3)
    expect_equal(emr_extract("src")$src, 1:3)
    in_other_process({
        import_track("src", 4:6, override = TRUE)
        Sys.setFileTime(file.path(db, "src.nrtrack"), Sys.time() - 100)
        emr_db.reload()
    })
    expect_equal(emr_extract("src")$src, 4:6)
})

test_that("a physical and a logical track of the same name are not created at the same time", {
    skip_on_cran()
    dbs <- fresh_db_pair("lock_db_pair")
    in_background <- function(expr) parallel::mcparallel(tryCatch(expr, error = conditionMessage))

    # the physical track waits while the logical one is created
    lock <- lock_file(file.path(dbs[2], ".naryn"))
    jobs <- list(
        in_background(import_track("dx1", 1:3, space = dbs[2])),
        in_background(import_track("dx2", 1:3, space = dbs[2], override = TRUE)),
        in_background(emr_track.mv("tb", "dx3"))
    )
    Sys.sleep(1)
    expect_null(in_other_process(emr_track.logical.create(paste0("dx", 1:3), rep("ta", 3), list(NULL, NULL, NULL))))
    unlock_file(lock)
    for (job in jobs) expect_match(toString(suppressWarnings(collect_process(job))), "already exists")

    # and the other way round
    lock <- lock_file(file.path(dbs[1], ".naryn"))
    job <- in_background(emr_track.logical.create("dy", "ta"))
    Sys.sleep(1)
    expect_null(in_other_process(import_track("dy", 1:3, space = dbs[2])))
    unlock_file(lock)
    expect_match(toString(suppressWarnings(collect_process(job))), "already exists")

    emr_db.reload()
    expect_equal(emr_track.logical.ls(), paste0("dx", 1:3))
    expect_equal(emr_track.ls("^d", db_id = dbs[2]), "dy")
    expect_equal(emr_extract("dy")$dy, 1:3)
})

test_that("a variable is not set on a track that is moved or removed in the meantime", {
    skip_on_cran()
    db <- fresh_db("lock_db_var_set")
    for (type in c("physical", "logical")) {
        if (type == "logical") emr_track.logical.create("x", "ta") else import_track("x", 1:3)
        for (change in list(
            function() emr_track.mv("x", "y"),
            function() emr_track.rm("y", force = TRUE)
        )) {
            track <- if (emr_track.exists("x")) "x" else "y"
            emr_track.var.set(track, "v0", 0)
            set <- function() {
                emr_track.var.set(track, "v", {
                    in_other_process(change())
                    1
                })
            }
            expect_error(set(), "does not exist")
        }
    }
    expect_equal(list.files(c(db, file.path(db, "logical")), "^[.][xy][.]|tmp|file", all.files = TRUE), character())

    # while it waits for the lock
    list_file <- file.path(db, ".naryn")
    file.copy(list_file, file.path(db, "list"))
    import_track("x", 1:3)
    lock <- lock_file(list_file)
    job <- parallel::mcparallel(tryCatch(emr_track.var.set("x", "v", 1), error = conditionMessage))
    Sys.sleep(1)
    file.rename(file.path(db, "list"), list_file)
    unlink(file.path(db, "x.nrtrack"))
    unlock_file(lock)
    expect_match(toString(suppressWarnings(collect_process(job))), "moved or removed by another session")
    expect_false(dir.exists(file.path(db, ".x.var")))
})

test_that("variables that are set and removed by concurrent sessions are all kept", {
    skip_on_cran()
    fresh_db("lock_db_var_loops")
    emr_track.logical.create("l", "ta")
    for (track in c("ta", "l")) {
        jobs <- lapply(1:3, function(i) {
            parallel::mcparallel({
                missing <- 0
                for (k in 1:200) {
                    emr_track.var.set(track, paste0("v", i), k)
                    missing <- missing + !identical(emr_track.var.get(track, paste0("v", i)), k)
                    emr_track.var.rm(track, paste0("v", i))
                }
                missing
            })
        })
        expect_equal(lapply(jobs, collect_process), list(0, 0, 0))
        expect_equal(emr_track.var.ls(track), character())
    }
})

test_that("emr_track.var.ls does not list the variable that is being written", {
    db <- fresh_db("lock_db_var_ls")
    emr_track.var.set("ta", "a", 1)
    emr_track.var.set("ta", "b", emr_track.var.ls("ta"))
    expect_equal(emr_track.var.get("ta", "b"), "a")
    expect_equal(emr_track.var.ls("ta"), c("a", "b"))
    emr_track.var.set("ta", "b", emr_track.exists("ta"))
    expect_true(emr_track.var.get("ta", "b"))
    emr_track.var.rm("ta", "a")
    expect_error(emr_track.var.rm("ta", "a"), "does not exist")
    emr_track.var.rm("ta", "b")
    expect_equal(list.files(db, "^[.]ta", all.files = TRUE), character())
})

test_that("a logical track whose source is gone can be removed", {
    db <- fresh_db("lock_db_no_source")
    emr_track.logical.create("l", "ta")
    unlink(file.path(db, "ta.nrtrack"))
    emr_db.reload()
    expect_false(emr_track.readonly("l"))
    expect_error(emr_track.mv("l", "m"), "Source track ta not found")
    expect_equal(emr_track.logical.ls(), "l")
    emr_track.rm("l", force = TRUE)
    expect_equal(emr_track.logical.ls(), character())
})

test_that("the first query after patients.dob was changed can use it in the expression", {
    skip_on_cran()
    db <- fresh_db("lock_db_new_dob")
    ids <- 1:1000
    import_track("patients.dob", rep(0, length(ids)))
    emr_vtrack.create("age", "patients.dob", func = "dt2.earliest", time.shift = c(-100, 0))
    withr::defer(emr_vtrack.rm("age"))
    queries <- list(
        function() emr_dist("age", c(0, 10, 20), iterator = 5, stime = 5, etime = 15),
        function() emr_extract("age", iterator = 5, stime = 5, etime = 15),
        function() emr_extract("patients.dob", iterator = "patients.dob"),
        function() emr_screen("age > 5", iterator = 5, stime = 5, etime = 15)
    )
    right <- lapply(queries, function(query) query())
    for (i in seq_along(queries)) {
        # the file of the ids is now older than the track
        Sys.setFileTime(file.path(db, "patients.dob.nrtrack"), Sys.time() + 10 * i)
        expect_equal(in_other_process(queries[[i]]()), right[[i]])
    }
})
