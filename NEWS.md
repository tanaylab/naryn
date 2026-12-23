# naryn 2.7.6

* Fixed metadata written by one session being overwritten by another session that writes at the same time. Each of these files is rewritten as a whole, and is now read again under its lock before it is changed:
    * Logical tracks: a session wrote the list it had in memory, so logical tracks that other sessions created disappeared from `emr_track.logical.ls` and ones they removed came back.
    * Attributes: `emr_track.attr.set` and `emr_track.attr.rm` on several tracks released the lock after each track and then rewrote the attributes file of the db from memory.
    * Entries: `emr_entries.set`, `emr_entries.rm` and `emr_entries.rm_all` took no lock.
* `entries.yaml` and the files of logical tracks are now written to a temporary file and renamed, so a reader never finds them partial or empty.
* `emr_track.attr.set` and `emr_track.attr.rm` on several tracks change nothing if one of the tracks does not exist. Before, the attributes of the tracks preceding it were changed.
* `emr_track.logical.create` with several tracks that fails midway now lists the tracks it created before the error.
* A logical track is removed from the list only if its file does not exist. If its file cannot be read, the call fails and the list stays as it was.
* The `logical` directory of a new db can be accessed by the group of its owner. In an existing db the owner should run `chmod g+x` on it.
* `emr_db.connect` with `do_reload = TRUE` no longer empties the attributes file of the db in a new session, and `emr_db.reload` keeps the attributes of tracks that other sessions add while it runs.
* A missing or corrupted list of logical tracks is rebuilt from the files of the logical tracks, and not from what the session remembers.
* A logical track that failed to be created is no longer listed in the session.
* Fixed crashes when a logical track was removed by one session while another one read it, and in `emr_track.logical.create` and `emr_track.logical.rm` of several tracks without a connected db.
* A warning about a corrupted file no longer leaves the db locked when it is caught by `tryCatch` or turned into an error.
* Rewriting `entries.yaml` keeps its group and follows a link. Waiting for another session that writes to it can be interrupted.
* The `.ids` file is written to a temporary file and renamed, under a lock. It was truncated while other sessions had it mapped to their memory.
* Attributes with an empty value are kept when another attribute of the track is set and when the db is reloaded. Older versions can still read the attributes files, but drop the attributes with an empty value when they change or reload them.
* `emr_track.addto` no longer loses the records that another session adds to the track at the same time. Only one of several sessions that create a track of the same name succeeds, unless `override = TRUE`.
* `emr_track.rm`, `emr_track.mv` and `emr_track.logical.rm` remove the attributes of the old name, so a new track of that name does not get them. Attributes that were left by older versions are removed by `emr_db.reload`.
* `emr_track.mv` of a logical track keeps its variables, fails if there is a track of the new name (the logical track was removed), and accepts a `space` with upper case letters.
* Fixed the error message of `emr_track.mv` when the file of the track cannot be moved.
* A track that cannot be written completely, for example because the disk is full, no longer replaces the existing track. **All the records of the track were lost.**
* `emr_track.mv` to a db on another file system copies the whole track, and removes the original only then. **Tracks of more than 2 GB were cut, and the original was deleted.**
* A truncated file of a logical track is refused with a warning. The missing values were taken as 0.
* `emr_track.attr.set` and `emr_track.attr.rm` fail if another session removes or moves the track in the meantime. The attribute could be written for a track that is no longer there. With several dbs nothing is changed if one of the tracks is missing.
* A warning that is turned into an error, by `options(warn = 2)` or by `tryCatch(warning = )`, no longer leaves the session in a broken state, in which later calls could crash. **Warnings are now raised when the call ends**, also the one about a beat iterator without a filter.
* A query uses the tracks as they were when it started, also when its expressions call functions of `naryn` and the tracks are replaced in the meantime. It could crash or mix old and new records.
* `emr_db.connect` and `emr_db.unload` in an expression of a query are an error. They crashed the session.
* `naryn` requires R 3.5.0 or later.
* Waiting for another session that writes to the db can be interrupted, and on NFS it ends within a fraction of a second after the other session has finished. It could take up to a minute.
* Only one of several sessions that create a logical track of the same name succeeds. **The track of the first one was overwritten by the others.**
* `emr_track.import` and `emr_track.create` refuse the name of a logical track in every db, **also with `override = TRUE`**. With such a pair some functions used the logical track and others the physical one, so they returned different patients. In a db that has such a pair already, `emr_track.rm` and `emr_track.mv` apply to the logical track: rename it to be able to use both.
* `emr_track.mv` of a logical track that fails leaves the track as it was. **The logical track was deleted**, for example if the new name was not valid.
* `emr_track.mv` refuses to move a track that is the source of logical tracks out of the global db. **The logical tracks were deleted.** It also refuses to overwrite a track that is hidden by the track of another db.
* `emr_track.rm` removes the logical tracks that depend on the track together with it, and fails if another session has created one in the meantime.
* Using a logical track whose source does not exist is an error. It crashed the session.
* `emr_db.subset` refuses a `fraction` that is `NaN` or `NA`. It crashed the session.
* Logical tracks can be created in a db that version 2.7.5 created, without calling `emr_db.reload` first.
* A new track, or a track that is moved to a new name, does not get the variables that an earlier track of this name left behind. Overwriting a track and adding to it keep its variables, as before.
* `emr_track.ls` and `emr_track.exists` accept a `db_id` that ends with a slash or is a relative path. They found no tracks.
* After `emr_db.connect` or `emr_db.reload` fails in an expression of a query, the session stays connected as it was.
* `emr_track.mv` and `emr_track.rm` move and remove the variables of a track together with it. **Variables were lost** when another session created a track of the old name at that moment, or when they could not be copied to a db on another file system: the track is not moved then.
* `emr_track.rm` and `emr_track.mv` of a track that hides one of the global db keep the logical tracks whose source is the one of the global db. **The logical tracks were deleted**, and such a track could not be renamed.
* `emr_track.create` without `override` refuses to overwrite the file of a track that is not in the list of the tracks of the db, as `emr_track.import` does.
* `emr_track.logical.create` with values fails if another session has just replaced the source with a track that is not categorical.
* A function in an expression that itself queries the db no longer spoils the values of the tracks and of `EMR_TIME` in this expression (**the result was wrong**, for example with `f(x) + x`, when `f` extracts `x` too). The expressions of the inner query find the variables of the function that calls it, and not the ones of the outer query.
* The first query after `patients.dob` was changed, or after its db was copied, can use `patients.dob` in the expression, for example in a virtual track for the age. **It crashed the session** or failed.
* In an expression of a query `patients.dob` cannot be changed. The records that were added after it in the same expression were checked against the old ids.
* `emr_track.info` of a logical track is an error if another session renames or removes its source at that moment. It crashed the session.
* Overriding a track of a db that the user cannot write to, and removing or renaming a track in another db while such a db is connected, work. They failed with "Failed opening file" after the file of the track was changed.
* An open session no longer misses a change that another session makes to the lists, the attributes or the tracks within one tick of the clock of the file system, or a new file of a track that is older than the previous one. **It went on with the old records.**
* Two sessions cannot create a logical track and a track of the same name in another db at the same time.
* `emr_track.var.set` and `emr_track.var.rm` wait for other sessions that write to the db, and fail if the track is moved or removed in the meantime. **Variables were lost** when two sessions set and removed variables of one track, or when the track was moved at that moment.
* `emr_track.var.ls` no longer lists the temporary file of a variable that is being written.
* All the sessions that write to a db should use this version: an older one can still overwrite the changes of others.
* Fixed the `stddev` function of virtual tracks. **Its results change for any window with more than two values.** They were too large, the more so the larger the mean of the values: 336.5 instead of 19.6 for 10 values around 1000, and 9.45 instead of 9.44 for 10 values around 5.
* Fixed `emr_track.percentile` for integer values: it returned `NaN`.
* A virtual track with a filter lost records with reference -1, or gave them the value -1, when there was another record at the same time.
* Logical tracks find values that a track cannot keep exactly. Tracks keep 4 byte floats, so a whole number above 16,777,216 can be rounded, for example 1110008970 to 1110008960. **A filter on a logical track of such a value selected nothing**, and `emr_track.ids`, `emr_track.unique`, `emr_track.info` and the coverage functions found no records.
* With `keepref = TRUE`, a logical track that serves as the iterator returns only its own records. Records with other values were returned too, when their reference or that of another record at the same time was -1. `emr_track.info` counted them as well.
* A record with reference -1 passes a filter with `keepref` at every reference, as documented. It was missed when the source of the filter had records with other references at the same time.
* The `size` and `exists` functions of virtual tracks return 0, and not `NaN`, at points where the whole window of the virtual track is before time 0.
* A filter without `val` on a virtual track selects the points at which the virtual track has at least one record: `params` and `keepref` of the virtual track are respected, and `time.shift` of the filter is always added to the one of the virtual track (also with `val`), even when they are equal. **Such filters can now select other points than before.**
* Filters on virtual tracks use `id.map`, and use and keep `keepref`. A filter on a virtual track with an `id.map` needs an explicit iterator now; before, the map was ignored. Fixed combinations of virtual tracks with filters and `time.shift`.
* `emr_filter.create` refuses `expiration` on a virtual track when it cannot work, instead of failing when the filter is used.
* Fixed `emr_filter.attr.val` and `emr_filter.attr.src` on logical tracks: a new `val` was ignored, and an alias of a track selected nothing. Fixed `operator` on logical tracks with values.
* An empty vector such as `numeric(0)` in `val` of a filter or in `params` of a virtual track is an error. **It selected all the records of a physical track**, and none of a logical track with values. `NULL` and `c()` still mean all the values.
* `emr_filter.create` passes `operator` on when `src` is a vector. An operator other than "=" requires a single `val`, also on categorical tracks.
* Fixed `emr_vtrack.attr.id.map`, which had no effect, and `emr_vtrack.attr.params` and `emr_vtrack.attr.src` on logical tracks. `emr_vtrack.attr.params` refuses `NA` together with other values, as `emr_vtrack.create` does.
* The functions that set attributes of filters and virtual tracks accept `NULL` where the create functions do, and `emr_filter.attr.src` accepts a virtual track.
* Fixed `emr_vtrack.create_from_name` for a vector of names, fractions, negative params and params without a function.
* A call that fails because no db is connected no longer changes the umask of the session, and no longer makes later calls ignore the options or crash.
* Multitasking no longer collects child processes that other code of the session started, such as those of the `parallel` package and of `pipe`.
* The C++ functions are registered, so a call with a wrong number of arguments is an error.
* Fixed `emr_cor` with `dataframe = TRUE` when an expression is repeated in `cor.exprs`: the rows were multiplied (1024 rows instead of 4 for two equal expressions and one bin). A repeated `factor.expr` was an error.
* `emr_dist` and `emr_cor` fail when the last expression has no breaks. **Such an expression was silently ignored before.**
* Fixed `emr_ids_coverage` when `ids` is the name of a logical track and there is no filter or time scope: it failed with "Track does not exist".
* `emr_ids_coverage` and `emr_ids_vals_coverage` find a data frame of the calling function that is used in `filter` also for logical tracks and for filters on virtual tracks.
* Fixed `emr_char2time`. **Its results change** in two cases: the hours of all the times were lost if one of the strings had no hour, as the strings of midnight that `emr_time2char(show_hour = TRUE)` returns, and an hour that is skipped by daylight saving time in the time zone of the session came back an hour late. The results no longer depend on the time zone of the session.
* `emr_char2time` accepts times such as `2016-09-02T07:00:00` and `2016-09-02 07`, and refuses any other text after the date or the time, such as PM or a time zone. **The hour was silently lost: these times became midnight, and 7 PM became 7 AM.**
* `emr_time2char(show_hour = TRUE)` writes the hour of midnight too, as its help page says.
* `emr_posix2time` and `emr_char2time` return `NA` for missing values. They were an error.
* `emr_db.connect` with an empty vector is an error. It read invalid memory before.
* `emr_monthly_iterator` and `emr_yearly_iterator` do not return a time after `etime`. **Before, the hour of `etime` was ignored, so the last point could be later on the same day.**
* `emr_annotate` returns all the matching pairs of rows, as its help page says. **Its results change when references of -1 meet other references at the same id and time, or when rows are repeated:** rows of `NA` were added after matching ones, and matching rows were missed.
* Fixed the error messages about an expression that does not produce a logical or a numeric result, which were swapped.
* Setting or removing an entry no longer rounds the numbers of the other entries to 7 digits. They are read back as they were.
* The last entry of `entries.yaml` keeps the new line at its end. It was lost when the entries were read.
* Entries are no longer listed, nor written back by the next change, after `entries.yaml` was removed.
* Connecting to a single db after several ones no longer leaves `.naryn$EMR_UROOT` at the last db of the previous connection.
* After `emr_db.reload` fails no db is connected, and `emr_db.ls` says so. The functions of the entries fail then with "Database root directory is not set".
* `emr_track.dbs` returns every db once, in the order of the connection, also after connecting to the same dbs in another order.
* A track that exists in several dbs no longer disappears when its file is removed from the last of them by another session, or by hand before `emr_db.reload`. It is taken from the previous db.
* Fixed a crash after an error in `emr_track.info` of a logical track.
* `emr_track.logical.create` of several tracks no longer overwrites a logical track that another session created. Values which are not whole numbers in the range of integers, and an empty vector of values, are refused before anything is written.
* Fixed `emr_db.subset` on a logical track without values, and `emr_track.info` on logical tracks: a minimum or maximum of 0 was `NaN`, unique values were counted as integers, and the limits were wrong when there are no records.
* Queries on logical tracks with values no longer leave filters in `emr_filter.ls`.
* `emr_track.addto` works on logical tracks without values.
* `emr_track.readonly` returns `TRUE` for a logical track whose source is read-only, as documented. `emr_track.addto`, `emr_track.mv`, `emr_track.rm`, `emr_track.var.set` and `emr_track.var.rm` refuse such a logical track.
* `emr_track.ls` uses `ignore.case`, `perl`, `fixed` and `useBytes` also for attributes.
* `emr_track.import` and `emr_track.addto` refuse ids, times and references which are out of range, missing or not whole numbers, with the line of the file or the row of the data frame. They were cut to 32 bits or rounded down. Numbers in a data frame may differ from a whole number by up to 1e-6, as `0.1 * 3 * 10` does, and are rounded to the nearest one. The same holds for data frames used as the source of a virtual track.
* Automatic names of filters and virtual tracks are exact: numbers were rounded to 4 digits and could lose the minus sign, so that a filter could silently replace another one. **Names of such numbers change**, all the others stay the same.
* `emr_vtrack.create_from_name` keeps `params = NA`.
* A `filter` which is not a string with an expression is refused by all the queries. An empty one crashed the session.
* `emr_filter.create` refuses `val` which is not numeric also on logical tracks.
* Fixed filters on virtual tracks with a long `filter`.
* **Tracks which select different records of the same physical track cannot be used together without an iterator**, such as two logical tracks with different values, or a logical track with values and its source, also through virtual tracks. Such calls are now an error. Before, the records of the first track were used: if it was the logical track, the records of the others were missing. Calls in which the first track has all the records, such as the physical track followed by the logical one, worked and need an iterator now, so that the result does not depend on the order.
* A filter on a virtual track with another `time.shift` no longer needs an explicit `iterator`.
* Fixed filters on virtual tracks over a data frame, and on virtual tracks whose own `filter` is a data frame in the environment of the caller.
* Fixed filters with `val` on a virtual track with a `filter`, when the function is `exists` or `size` and `val` includes 0.
* Fixed filters on a virtual track with a `filter` and an `id.map` with time shifts: records outside of `stime` and `etime` of the query were lost.
* Filters without `val` count records whose value is `NaN` also when the virtual track has a `filter` or an `id.map`.
* A filter with `val` and a single `time.shift` on a virtual track looks at the shifted hour also when it is not a point of the iterator, as a filter on a track does. **Such filters can now select more points than before.** With a window of several hours only the points of the iterator are looked at, and the help page says so.
* Fixed `emr_track.create` with a filter of several terms on a logical track with values: the filter was evaluated as R code, which was an error or a crash.
* `emr_track.import` and `emr_track.addto` refuse an invalid last line which has no new line at its end. **It was silently ignored before.**
* `emr_ids_vals_coverage` ignores the missing values of a categorical track. **Another value was missing from the result**, and the session could crash.
* `emr_dist` and `emr_cor` fail when the breaks are `NULL` and the virtual track is over a data frame. They crashed the session.
* Missing values in the breaks of `emr_dist` and `emr_cor` are an error. **Infinite breaks give the right counts**: `emr_dist` with breaks such as `c(-Inf, 0, Inf)` or `c(0, Inf)` put the values in a wrong bin or in none.
* `emr_summary`, `emr_cor` and the functions `lm.slope` and `lm.intercept` of virtual tracks no longer lose precision when the values are much larger than their standard deviation. `emr_summary("track + 1e9")` returned a standard deviation of `NaN`.
* Fixed `!filter` as a part of a filter with `|`, such as `f1 | !f2`. **It could select points that pass neither side**, after the last point that the negated filter excludes.
* With `keepref = TRUE`, the value of a record whose reference is -1 is used at every reference, as the documentation of virtual tracks says and as filters do. **It was missing at all references other than -1.** A track that serves as the iterator returns the value of each of its own records, also if records with and without a reference are at the same hour. **The value of the record without a reference was replaced by the average of all of them** (-1 if the track is categorical). The same goes for logical tracks and for virtual tracks with `keepref = TRUE` whose source is that track.
* Fixed a data frame of time intervals (`stime`, `etime`), such as the results of `emr_yearly_iterator` and `emr_monthly_iterator`, used as a filter or together with one. **The points of all the ids but the first ones were missing**, or selected if the filter was negated.
* Fixed a data frame of id-time intervals used as a filter or together with one: points outside of `stime` and `etime` were returned when none of the intervals overlaps them, and with a subset of ids a negated filter could return points of an id that it excludes.
* `emr_filter.create` accepts `expiration` when none of the requested values is in the logical track. The filter selects nothing.
* Fixed filters on a virtual track whose own `filter` includes a negated filter with `keepref`: points with several references were lost.
* The defaults of the options `emr_min.processes` and `emr_max.processes` are at most 32. On computers with more than 40 cores long queries used more processes, which made them slower.
* `emr_posix2time` and `emr_char2time` have a clear error for numbers and other values that are not dates.
* `min.val`, `max.val` and `num.unique.vals` of `emr_track.info` on a logical track use the values of its own records. They could be -1 when a record with reference -1 had another record at the same time.
* `emr_ids_coverage` and `emr_ids_vals_coverage` go only over the own records of a logical track. **They could count ids whose records have other values, or miss ids**, when there were records with reference -1.
* Removed `.create_logical_track_filter`, an internal function that is no longer used.
* The `filter` of a virtual track with an `id.map` no longer loses the records of ids which are mapped to but are outside of the current subset.

# naryn 2.7.5

* Fixed the db that owns a track being decided by which track list was read last instead of by db priority. Reading a db's track list handed it every track it has a file for, even when a db of higher priority held the track - and `emr_track.create`/`emr_track.import` with `override = TRUE` force exactly that read, by touching every track list file so the overridden copy can be picked up again. The overriding write therefore undid itself:
    * reads went back to the overridden copy, silently returning the old data;
    * the track was then attributed to the wrong db, so the next write to its own db rewrote that db's track list without it, leaving a `.nrtrack` file that `emr_track.exists` could not see and that made every later rebuild fail with `File ... already exists`;
    * `emr_track.rm` removed the overridden copy, in another db, instead of the overriding one.
* Fixed `TrackInfo::dbs`, the list of other dbs holding a copy of a track, being dropped whenever a track was loaded on its own rather than through a full reload. It is now rebuilt from the filesystem, which also repairs entries recorded by earlier versions.
* Disconnecting a db now removes it from the cascade of the tracks it used to shadow, so `emr_track.dbs` no longer reports a db that is no longer connected.
* A track list file now records each shadowed copy with its own file's modification time rather than the owning db's, so a session that later connects that db without the owner no longer compares its cached track against a foreign timestamp.
* Writing a track into a db while a db of higher priority holds an unregistered file for the same name now warns. Every existing guard tests the tracks loaded in memory, so this case - the stranded state above, seen from the other side - went through silently.

# naryn 2.7.4

* Fixed four holes in the 2.7.0 locking mechanism, where readers stopped taking a lock and rely on writes being committed by `rename`:
    * The per-track attributes file was still written in place, so a reader could observe it partial or empty. It is now staged and renamed like every other metadata write.
    * `emr_track.attr.set` took no lock at all, while being a read-modify-write of both the per-track file and the db's aggregate attributes cache. Two setters on *different* tracks never contended, and the loser's attribute disappeared from the cache that fresh sessions read.
    * A nested writer-lock acquire on the same path silently released the outer lock, because closing any fd on a file drops every `fcntl` lock the process holds on it. The helper is now reentrant.
    * A failed commit rename was discarded silently instead of raising an error.
* Directory scans no longer abort when a file disappears between `readdir` and `stat` - staged `.tmp` files and NFS silly-rename entries are transient and are now skipped.

# naryn 2.7.3

* Fixed a segfault on any track expression that does not yield exactly one usable parsed expression. Three routes to the same crash: input that parses to nothing (`""`, whitespace, a bare comment), where `R_ParseVector` reports `PARSE_OK` but returns a zero-length list; the literal `NULL`, which parses to a length-1 list whose only element is `R_NilValue`; and - the largest set - anything `parse()` outright rejects (`";"`, `"track +"`, `"foo("`, an unterminated string), where the R error was swallowed by `R_tryEval` inside `get_expression_vars()` and the C++ caller carried on to crash later. Measured across 29 degenerate inputs: 22 crashed the R process before, none do now, and legitimate expressions are unaffected.

# naryn 2.7.2

* `emr_track.create` and `emr_track.import` can now rewrite a track in its own db when `override = TRUE`. Previously `override` only covered shadowing a track from another db, and rewriting in place required `emr_track.rm()` first - which left the track missing for the whole rebuild, so anything reading it in that window failed.
* Track writes are now staged to a temporary file and renamed into place. `rename(2)` replaces the target atomically, so a concurrent reader always sees either the complete previous track or the complete new one. `emr_track.import` already staged, but unlinked the target before the move, which reopened the same window.
* Note that rewriting a track in place is not the same as `emr_track.rm()` followed by a fresh write: the track's attributes, variables and file permissions are kept, so anything the previous write set and the new one does not will survive the rewrite. Remove the track first if you need a clean slate.
* A read-only track can no longer be overridden in its own db, matching `emr_track.rm`, `emr_track.mv` and `emr_track.addto`.

# naryn 2.7.1

* Merged the CRAN-portability fixes from 2.6.32-2.6.34 onto the new locking mechanism introduced in 2.7.0.

# naryn 2.7.0

* **breaking change**: Use a new locking mechanism for the database files. Please do not use old and new versions of the package in the same database.

# naryn 2.6.34

* Fixed CRAN pre-test warning about `pipe.Rd` documenting usage for re-exported `%>%`.

# naryn 2.6.33

* Replaced non-API C entry point `Rf_findVar` with `R_getVar`/`R_getVarEx` for R 4.6.0 compatibility.

# naryn 2.6.32

* Fixed C++20 deprecation warnings: removed `std::rel_ops` usage and fixed enum arithmetic.

# naryn 2.6.31

* Removed non-API calls to `Rf_GetOption` in the C++ code.

# naryn 2.6.30 

* Removed non-API calls to R in the C++ code.

# naryn 2.6.29 

* Fixed *noRemap* additional issue by adding `Rf_` prefix in the c++ code.

# naryn 2.6.28 

* Fix: `emr_track.mv` did not move track attributes. 
* "exists" virtual track function without parameters now checks for existence of any value.

# naryn 2.6.27

* Fix: do not truncate expression names in `emr_extract` when `tidy=TRUE`.

# naryn 2.6.26 

* Fixed compilation warnings on M1 Mac.
* Added `emr_time2posix`, `emr_posix2time`,  `emr_time2char` and `emr_char2time` functions.

# naryn 2.6.25

* Fixed clang warnings.
* Fix: filter name to include operator when name is automatically generated

# naryn 2.6.24

* Allow filters names with a dot when creating an automatic virtual track name.
* Fixed an error when multiple processes are calling `emr_track.var.set` on the same track.

# naryn 2.6.23 

* Fixed memory misalignment errors.

# naryn 2.6.22

* Added `emr_filters.info` that returns filters information given a filter expression (e.g. `f1 | f2`).
* Bug fix: vtrack on logical track to categorical track with no parameters returned an wrong results.
* Fixed clang-UBSAN error when creating an empty track.
* Added "modification_time" to `emr_track.info`.

# naryn 2.6.21

* Removed C++11 specification from Makevars.

# naryn 2.6.20

* fixed some CRAN warnings.

# naryn 2.6.19

* fix: `emr_vtrack.create` with `func="exists"` returned NA instead of 0 when the track didn't have any value at the iterator interval.


# naryn 2.6.18 

* Fix: deal with complex filters in `emr_vtrack.name` and `emr_vtrack.create_from_name`.

# naryn 2.6.17

* New functions: `emr_vtrack.name` and `emr_vtrack.create_from_name` allow creating virtual tracks 
with standard names. 

# naryn 2.6.16

* Added some examples to the documentation.
* Fix: crash when calling `emr_track.create` with `expr=''`

# naryn 2.6.15

* Added entries - a key/value store for storing simple strings and numbers in a `naryn` database. See `emr_entries.ls`, `emr_entries.get`, `emr_entries.set`, `emr_entries.rm` and `emr_entries.reload`.
* Added `string_to_var` and `var_to_string` functions to generate valid variable names from strings.
* `emr_track.rm` can now accept multiple tracks as input. 
* Do not allow importing patients that do not appear at `patients.dob`.
* Fixed issue #83
* Fix: `emr_track.rm` returned an error when given `character(0)`.

# naryn 2.6.14 

* Added <cstdint> include in order to compile with gcc13

# naryn 2.6.13 

* Fixed c++ clang-UBSAN and gcc-UBSAN errors.  
* Fixed `rchk` warnings.

# naryn 2.6.12

* Fixed: hang when all iterator intervals were outside of `stime` and `etime`. 

# naryn 2.6.11

* Fixed an additional clang warning.

# naryn 2.6.10

* removed `emr_traceback` function
* Fixed C++ compilation warnings and possible memory leaks.

# naryn 2.6.9 

* Removed global variables from the package - EMR_ROOTS, EMR_GROOT, EMR_UROOT, EMR_FILTERS and EMR_VTRACKS are now a part of a dedicated environment called `.naryn`. You can access them using `.naryn::EMR_ROOTS` etc. 

# naryn 2.6.8 

* Optimized the performance of the `emr_track.exists` function.

# naryn 2.6.7

* Check that attributes are in ASCII format.

# naryn 2.6.6

* Allow duplicated tracks when running `emr_track.attr.set` in batch mode.

# naryn 2.6.5

* Added batch mode for `emr_track.attr.set` and `emr_track.attr.rm`.
* Added `include_missing` parameter `emr_track.attr.export` allowing missing tracks and attributes.

# naryn 2.6.4 

* Added support for filters which are based on virtual tracks. 

# naryn 2.6.3

* Added support for operator based filtering, see 'operator' argument in `emr_filter.create`
* Added support for track attributes to logical tracks. 
* Bug fix: dbs order was changed to lexicographical order on emr_db.connect.
* Bug fix: stray logical tracks on non-global dbs were shown.
* Bug fix: `emr_time` functions failed when there was an `NA` in an integer vector.
* Bug fix: `emr_track.attr.get` returned attribute name instead of value.
* `emr_track.var.get` now returns `NULL` when variable doesn't exist.
* Make sure logical tracks cannot be created on non-global db. 
* Added `db_id` parameter to `emr_track.ls`
* Removed cpp11 package dependency


# naryn 2.6.2

* Added support for multiple databases. 
* New functions: `emr_filter.name` and `emr_filter.create_from_name` allow creating filters 
with standard names. 
* Bug fix: allow calling `emr_track.logical.create` when values are a list of length 1. 
* Bug fix: wrong results when creating virtual track where the source is a logical track 
without parameters. 

# naryn 2.6.1

* Added support for logical tracks. 
* `emr_filter.create` and `emr_vtrack.create` now return silently the name of the filter/vtrack.
* Allow addition of entries with the same id/time/values to `emr_track.addto`. 
* `emr_dist` and `emr_cor` now have a `dataframe` parameter that returns the results in a tidy format. 
* Bug fix: wrong results in `emr_dist` when `right=FALSE` and values were a fraction.
* Added convenience time functions (emr_time, year, months etc). 
* Support periodic iterators: `emr_monthly_iterator`, `emr_yearly_iterator`
* Use the `devtools` ecosystem: `roxygen` documentation and `testthat` for tests.
* Added a `NEWS.md` file to track changes to the package.

# naryn 2.6.0

*  New concept: track attributes
*  New functions: emr_track.attr.get, emr_track.attr.set, emr_track.attr.rm, emr_track.attr.export.
*  Support filtering by track attributes in: emr_track.ls, emr_track.global.ls, emr_track.user.ls.

# naryn 2.5.10

*  Fixed an occasional crash in functions receiving a track expression.
*  Redirect all messages and progress to stderr instead of stdout.

# naryn 2.5.9

*  Fixed a resource leak effecting nearly all functions but manifesting mainly in emr_ids_coverage and emr_ids_vals_coverage by "protection stack overflow" error.

# naryn 2.5.8

*  Bug fix in emr_track.mv: track variables are not moved.

# naryn 2.5.7

*  Bug fix in emr_track.mv: error when moving a file between different file systems.

# naryn 2.5.6

*  New function: emr_track.mv

# naryn 2.5.5

*  Bug fix: occasional memory corruption in track expressions using OR operator in the filter.

# naryn 2.5.4

*  Bug fix: occasional crash in emr_track.rm.
*  Bug fix: Ctrl+C doesn't stop emr_track.import.

# naryn 2.5.3

*  Bug fix: sub-second creation/deletion/modification of tracks in concurrent sessions might corrupt the database.

# naryn 2.5.2

*  emr_track.import, emr_track.addto: run-time and memory consumption improvements.

# naryn 2.5.1

*  Allow creation of empty tracks.

# naryn 2.5.0

*  Support concurrent sessions adding / deleting / modifying tracks. As long as the tracks files are not manipulated outside of naryn, sessions should always resync the changes at the beginning of a new transaction and hence access up-to-date version of tracks and up-to-date list of existing tracks. Manipulating track files outside of naryn requires emr_db.reload.
*  **emr_db.init**: split load.on.demand parameter to global.load.on.demand and user.load.on.demand.
*  **emr_db.init**: new 'do.reload' parameter.
*  Run-time improvement in **emr_db.init** when load.on.demand==FALSE: previously - rebuild list of tracks. Currently - read track list from '.tracks'.
*  Major run-time and memory consumption improvement in **emr_db.reload**: previously - rebuild list of tracks and reload <u>all</u> tracks into memory. Currently - rebuild list of tracks and reload <u>outdated</u> tracks (if load.on.demand==FALSE) or kick them out of memory (if load.on.demand==TRUE).
*  **emr_db.reload**: while rebuilding the list DB gets locked, concurrent transactions will need to wait till the task completes.
*  Currently - each transaction starts with fetching a track list from '.tracks', if '.tracks' had been modified between the transactions. Outdated tracks are unloaded from the memory (if load.on.demand==TRUE) or reloaded (if load.on.demand==FALSE).  
    Previously - new transaction continues using old track list and outdated tracks up until emr_db.reload is called.
*  Bug fix: '.ids' file is reloaded in each transaction even if the updated version of it is already in the memory.
*  emr_time2hour, emr_time2dayofmonth, emr_time2month, emr_time2year, emr_date2time do not require anymore to open a database.

# naryn 2.4.4

*  Removed MINID/MAXID constants from global environment.
*  IDs for Beat iterator and Time Interval take their ids from 'dob' track.
*  Bug fix in emr_track.import, emr_track.addto: crash when source data frame has 'ref' but no 'value' column.
*  Bug fix in Time Intervals iterator: in some cases ids outside of subset might be produced.
*  DB cache file format has changed. The file is now called '.tracks'. The first call to emr_db.init will recreate this file after a full DB reload.

# naryn 2.4.3

*  Removed MINTIME/MAXTIME constants from global environment.
*  All functions receiving stime/etime parameters and an iterator: defaults can no longer be used for stime/etime when the iterator type is Ids, Beat or Extended Beat.
*  DB cache file format has changed, the first call to emr_db.init will recreate this file after a full DB reload.

# naryn 2.4.2

*  Bug fix in emr_track.info: returned path is NULL.

# naryn 2.4.1

*  More robust handling of .naryn-cache file when several users simultaneously add / delete tracks. Might resolve various glitches when emr_db.reload() is needed.

# naryn 2.4.0

*  emr_vtrack.create / emr_vtrack.attr.src: allow 'src' to be a data frame. Syntax: src=list(data.frame, T/F), where T/F indicates whether the data is treated as categorical (otherwise: quantitative).
*  Bug fix in emr_filter.attr.src: error when 'src' is a data frame

# naryn 2.3.12

*  Bug fix: various functions may suddenly return an empty data frame

# naryn 2.3.11

*  Bug fix: crash if the period of beat / extended beat iterator is set to 0

# naryn 2.3.10

*  Bug fix: crash in certain scenarios while using 'filter' parameter. For example: filter="(track1 & track2) & (track3 & track4)"

# naryn 2.3.9

*  Bug fix in emr_filter.attr.src: error if 'src' is ID-Time table

# naryn 2.3.8

*  Bug fix in emr_filter.create: named filters become inconsistent if src of the existing filter is changed from global track to user track or vice versa
*  Bug fix in emr_vtrack.create: virtual tracks become inconsistent if src of the existing filter is changed from global track to user track or vice versa
*  Bug fix in emr_filter.ls: if filters exist with src based on user space tracks, only these filters are returned
*  Bug fix in emr_vtrack.ls: if virtual tracks exist with src based on user space tracks, only these virtual tracks are returned
*  Run time optimizations in emr_filter.create and emr_vtrack.create

# naryn 2.3.7

*  Bug fix in emr_db.subset: error if src==NULL
*  Bug fix in virtual track, func="stddev": crash when stddev is computed over a single value

# naryn 2.3.6

*  Bug fix in emr_track.percentile: lower bound is returned even if lower=FALSE

# naryn 2.3.5

*  Bug fix: MINTIME/MAXTIME may be wrongly set. As a result performance might be compromised and invalid results might be produced when defaults are used for stime,etime. Please call emr_db.reload() to set the correct values!

# naryn 2.3.4

*  Replaced "categorial" with "categorical" in all the parameters and documentation

# naryn 2.3.3

*  Bug fix: "child process ended unexpectedly" errors, crashes and hang ups whilst multitasking when running out of memory

# naryn 2.3.2

*  New iterator type: "Id-Time" Intervals (dataframe with 'id', 'stime', 'etime' columns)
*  New filter type: "Id-Time" Intervals

# naryn 2.3.1

*  Set/retrieve a single attribute of a virtual track via: emr_vtrack.attr.src, emr_vtrack.attr.func, emr_vtrack.attr.params, emr_vtrack.attr.keepref, emr_vtrack.attr.time.shift, emr_vtrack.attr.id.map, emr_vtrack.attr.filter
*  Set/retrieve a single attribute of a named filter via: emr_filter.attr.src, emr_filter.attr.keepref, emr_filter.attr.time.shift, emr_filter.attr.val, emr_filter.attr.expiration

# naryn 2.3.0

*  Filters can be applied now to the virtual tracks
*  emr_vtrack.create: new 'filter' parameter

# naryn 2.2.11

*  emr_vtrack.create: new "sample.time" function

# naryn 2.2.10

*  Switched from custom random seed control (options(grnd.seed=...)) to R's standard (set.seed)
*  emr_db.subset: 'seed' parameter removed
*  New function: emr_db.subset.info

# naryn 2.2.9

*  Issue a warning if beat / extended beat iterator is used without a filter and it produces more than options(emr_warning.itr.no.filter.size = ...) points (default: 100000). To suppress this type of warning use options(emr_warning.itr.no.filter.size = -1)

# naryn 2.2.8

*  emr_dist, emr_cor: new "right" parameter (similar to "cut" function)

# naryn 2.2.7

*  emr_vtrack.create: new "sample" function

# naryn 2.2.6

*  Bug in multitasking: buffer overflow and possible memory corruption when the child process generates an error

# naryn 2.2.5

*  emr_vtrack.create: time.shift column can now be used within 'id.map' data frame uniquely remapping times and not only ids

# naryn 2.2.4

*  Multitasking stability issues

# naryn 2.2.3

*  Bug fix in emr_screen: in multitasking mode returns wrong results
*  Bug fix: multitasking + debug mode might lead to hanging

# naryn 2.2.2

*  Bug fix in track expression evaluation engine: virtual track with func="size" returns NaN instead of 0 when no values fall into the iterator interval

# naryn 2.2.1

*  New function: emr_annotate

# naryn 2.2.0

*  New functions: emr_track.var.get, emr_track.var.set, emr_track.var.rm, emr_track.var.ls
*  emr_track.import, emr_track.create: introduce restrictions for track naming

# naryn 2.1.11

*  Bug fix in track expression evaluation engine: if two or more virtual tracks differ only by values (supplied in params) and are used in one track expression, the value of the first one is used for the rest

# naryn 2.1.10

*  Bug fix: in certain circumstances an error "Database was not loaded. Please call emr_db.init." is printed

# naryn 2.1.9

*  Bug fix in emr_filter.create: warning is issued when ID-Time table is used as source
*  Bug fix in emr_ids_coverage: when src is an ID-Time table and the filter is used "..emr_tmp_filter does not exist (9)" error is generated
*  Bug fix in emr_ids_vals_coverage: when src is an ID-Time table "..emr_tmp_filter does not exist (9)" error is generated

# naryn 2.1.8

*  New function: emr_track.percentile
*  emr_summary: renamed two members of the result member from "Total intervals"/"NaN intervals" to "Total values"/"NaN values"

# naryn 2.1.7

*  New functions: emr_track.exists, emr_vtrack.exists, emr_filter.exists
*  emr_filter.create, emr_vtrack.create - run-time optimizations

# naryn 2.1.6

*  New function: emr_track.ids
*  emr_ids_coverage - new additional parameters: stime, etime, filter
*  emr_ids_vals_coverage - run-time optimizations

# naryn 2.1.5

*  emr_filter.create: support vector of values for "val" parameter

# naryn 2.1.4

*  Redesigned emr_track.import function - supports data frame, does not allow anymore to add records to the existing track
*  New function: emr_track.addto
*  New "space" argument to emr_track.create function

# naryn 2.1.3

*  New filter on values for all virtual track functions applied to categorical tracks. The filter is given via "param" in emr_vtrack.create
*  Bug fix: virtual track function "exists" might not work on non-integer values where double(val) != float(val)

# naryn 2.1.2

*  Bug fix: various functions might hang when emr_debug and emr_multitasking options are both TRUE

# naryn 2.1.1

*  New virtual track functions for simple linear regression model: lm.slope, lm.intercept

# naryn 2.1.0

*  Bug fix: occasional defunc processes AND/OR hanging in multitasking mode

# naryn 2.0.6

*  Mild run-time optimizations due to switching to C++11

# naryn 2.0.5

*  Bug fix: MAXTIME and MAXID might be incorrectly set which might have grave effect on iterators, multitasking, etc. Please call emr_db.reload() on all your trackdbs
*  New option: emr_debug=T/F

# naryn 2.0.4

*  Bug fix in multitasking mode: child process does not die after generating an error

# naryn 2.0.3

*  Run-time optimization in a filter when NOT is applied to a list of time intervals

# naryn 2.0.2

*  Run-time optimization in a filter when NOT is applied to a list of ids

# naryn 2.0.1

*  emr_db.init: new "load.on.demand" parameter
*  emr_db.init: very fast run-time when "load.on.demand" parameter is used

# naryn 2.0.0

*  Multitasking for all functions that use track expression evaluation engine
*  emr_extract and emr_screen: new "sort" parameter
*  New R options controlling multitasking behavior: emr_multitasking, emr_min.processes, emr_max.processes
*  Run-time optimizations in track expression evaluation engine in single-task mode
*  Bug-fix: wrong iteration on dense tracks when subsets are used

# naryn 1.4.7

*  Bug-fix: in certain cases incorrect results when NOT is used in the filter
*  Run-time optimization when NOT is used in the filter

# naryn 1.4.6

*  emr_extract: receive track expressions as a vector
*  emr_extract: new "tidy" parameter
*  emr_extract: "colnames" parameter renamed to "names"
*  Run-time optimizations

# naryn 1.4.5

*  Run-time optimization on long filters
*  Run-time optimization when NOT operator is used in a filter

# naryn 1.4.4

*  Bug fix in filters: incorrect result when OR and NOT are used together

# naryn 1.4.3

*  Bug fix in filters: expiration and val produce incorrect results when used together
*  Bug fix in emr_db.init: occasional crash due to too many files open

# naryn 1.4.2

*  New functions: emr_ids_coverage and emr_ids_vals_coverage
*  Bug fix: MINTIME, MAXTIME, MINID, MAXID constants are not updated after emr_track.create, emr_track.import and emr_track.rm are called

# naryn 1.4.1

*  New function: emr_cor. Returns correlation statistics for each pair of a track expression vector

# naryn 1.4.0

*  New concept: subsets. Use subsets to define train / test sets. Please refer user manual for further details
*  New functions: emr_db.subset, emr_db.subset.ids
*  New option: emr_rnd.seed. Currently used by emr_quantiles

# naryn 1.3.3

*  New global EMR_TIME variable that stores the times of the current iterator
*  Return an empty data frame instead of NULL in emr_extract and emr_screen when result set is empty
*  Added user manual (still incomplete but covers already tracks, virtual tracks, track expressions and iterators).

# naryn 1.3.2

*  Run-time optimizations

# naryn 1.3.1

*  New iterator type: beat iterator aligned to the time that appears in a data frame or a track (aka birthday). Syntax:  
    iterator=list(period, data.frame(id=..., time=...))  
    iterator=list(period, trackname)  

    Note: each id must appear only once in the data frame / track.

# naryn 1.3.0

*  New concept: global tracks and user tracks. emr_track.import creates tracks in global tracks directory, emr_track.create does it in user tracks directory.
*  New functions: emr_track.create, emr_track.rm, emr_track.global.ls, emr_track.user.ls
*  emr_db.init: new user.dir parameter
*  emr_db.init: renamed root parameter to global.dir
*  emr_track.info: added file path to the output.
*  emr_track.import: removed reload_db parameter. Imported track will automatically be efficiently reloaded.

# naryn 1.2.1

*  emr_filter.create: new "val" parameter (slicing)
*  emr_filter.create: new "expiration" parameter. Please refer reference manual for usage.
*  Run-time optimizations

# naryn 1.2.0

*  New concept: named filters. No more parameters (time shift, keepref) are allowed in track expression filters. Please use named filters instead.
*  New functions: emr_filter.create, emr_filter.rm, emr_filter.ls, emr_filter.info
*  New virtual track functions: earliest.time, latest.time, closest.earlier.time, closest.later.time
*  emr_time2...: return NaN if the time is NaN
*  emr_time2...: return numeric instead of integer
*  4+5 = ability to use emr_time2... in track expressions
*  Bug fix in emr_track.import: do not allow creation of a track if identically named virtual track already exists

# naryn 1.1.8

*  emr_vtrack.create: new id.map parameter
*  emr_vtrack.create: renamed time_shift parameter to time.shift

# naryn 1.1.7

*  emr_dist: allow implicit breaks (use breaks=NULL) if the track expression constitutes of a categorical track or a virtual track that is based on a categorical track

# naryn 1.1.6

*  Run-time optimizations when track expression equals to a track or a virtual track

# naryn 1.1.5

*  New logical parameter in emr_track.import: "categorical"
*  Track format had been changed
*  New function: emr_track.unique - returns sorted unique values of a track. Hint: use this functions to set breaks when categorical track is used
*  emr_vtrack.create: "val" parameter had been removed
*  emr_vtrack.create: new functions "value", "size", "frequent", "exists"
*  emr_vtrack.create: functions "earliest", "latest" and "closest" return -1 in case of ambiguity for categorical tracks
*  Interpret data frame with id, time columns as patient-time even if ref column is missing
*  Bug fix: emr_db.init continues failing after it failed once (for example: due to invalid track format)

# naryn 1.1.4

*  New functions: emr_track.info, emr_summary
*  Enable patient ids to be used as iterators
*  Enable patient ids  to be used in filters
*  Patient ids format for 2 & 3: data frame with the first column named "id"
*  Enable time intervals to be used as iterators
*  Enable time intervals to be used in filters
*  Time intervals format for 5 & 6: data frame with the first columns named "stime" and "etime"
*  Run-time optimization when OR is used in iterator filter
*  Report error id-time list used for iterator / filter contains two records that differ only by reference when keepref == FALSE
10.  Bug fix in filter when time after shift precedes the epoch
11.  Bug fix in beat iterator: invalid progress report

# naryn 1.1.3

*  Enable beat iterator (iterator=integer) produce references if keepref=T
*  Support filters when beat iterator is used
*  1+2 means that one can now run complex iterators. For example iterator=track1 | track2, keepref = R can be simulated with help of a beat iterator and a filter as: iterator=1, keepref=R, filter="track1(R) | track2(R)"
*  Support filters when patient-time list is used as an iterator
*  Enable patient-time lists to be used in the filter. The syntax is identical to tracks, e.g.: filter="mylist1(F, c(10,20)) | track & !mylist2"
*  Prefetch track files into shared memory: initial emr_db.init is expected to be slower, however subsequent access to the tracks is faster

# naryn 1.1.2

*  Use shared memory to store tracks in RAM

# naryn 1.1.1

*  Added regression tests
*  Bug fix in emr_date2time: crash if year is out of range
*  Bug fix in emr_vtrack.create: functions percentile.upper.min, percentile.lower.min, percentile.upper.max, percentile.lower.max generate an error

# naryn 1.1.0

*  Added track filters. Examples of valid filters:  
    "track1", "track1(T)", "track1(F, 2)", "track1(F, c(10, 20))", "track1 & track2", "track1 | track2", "!track1", "!track1 & (track2(F, c(10, 20)) | !track3(T))"
*  Bug fix: track format changes depending on the OS.

# naryn 1.0.5

*  New function: emr_dist

# naryn 1.0.4

*  Increase the maximal number of simultaneously used virtual tracks to 10K

# naryn 1.0.3

*  Add "val" parameter to emr_vtrack.create

# naryn 1.0.2

*  Allow addition of data into the existing tracks emr_track.import (use "add" parameter)

# naryn 1.0.1

*  New functions: emr_quantiles, emr_track.import
*  Support new functions in virtual tracks: percentile.upper, percentile.lower, percentile.max.upper, percentile.max.lower, percentile.min.upper, percentile.min.lower
*  Track format changed, old track format is not supported anymore
*  New keepref parameter in emr_vtrack.create
*  Changes in vtrack evaluation

# naryn 1.0.0

*  First version
