#ifndef R_NO_REMAP
#  define R_NO_REMAP
#endif
#include <R.h>
#include <R_ext/Rdynload.h>
#include <Rinternals.h>
#include <stdlib.h>  // for NULL

#include "naryn.h"

extern "C" {
extern SEXP emr_covariance(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP,
                           SEXP);
extern SEXP emr_dbinit(SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_dbreload(SEXP);
extern SEXP emr_dbunload(SEXP);
extern SEXP emr_db_subset(SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_db_subset_ids(SEXP);
extern SEXP emr_db_subset_info(SEXP);
extern SEXP emr_track_exists(SEXP, SEXP, SEXP);
extern SEXP emr_logical_track_exists(SEXP, SEXP);
extern SEXP emr_track_names(SEXP);
extern SEXP emr_track_db_names(SEXP, SEXP);
extern SEXP emr_logical_track_names(SEXP);
extern SEXP C_emr_dist(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP,
                       SEXP);
extern SEXP C_emr_extract(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP,
                          SEXP);
extern SEXP emr_ids_dist(SEXP, SEXP, SEXP);
extern SEXP emr_ids_dist_with_iterator(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_ids_vals_dist(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_import(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_check_named_filter(SEXP, SEXP, SEXP);
extern SEXP emr_check_filter_attr_src(SEXP, SEXP);
extern SEXP emr_check_filter_attr_time_shift(SEXP, SEXP);
extern SEXP emr_check_filter_attr_expiration(SEXP, SEXP);
extern SEXP emr_create_logical(SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_remove_logical(SEXP, SEXP, SEXP, SEXP);
extern SEXP update_logical_tracks_file(SEXP, SEXP);
extern SEXP logical_track_vtrack(SEXP, SEXP);
extern SEXP emr_is_logical(SEXP, SEXP);
extern SEXP emr_logical_track_info(SEXP, SEXP);
extern SEXP emr_expr_logical_tracks(SEXP, SEXP);
extern SEXP emr_expr_physical_tracks(SEXP, SEXP);
extern SEXP emr_expr_virtual_tracks(SEXP, SEXP);
extern SEXP emr_ltrack_dependencies(SEXP, SEXP);
extern SEXP emr_logical_track_user_info(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP,
                                        SEXP, SEXP, SEXP);
extern SEXP C_emr_quantiles(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP C_emr_screen(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP C_emr_summary(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP C_emr_time2hour(SEXP, SEXP);
extern SEXP C_emr_time2dayofmonth(SEXP, SEXP);
extern SEXP C_emr_time2month(SEXP, SEXP);
extern SEXP C_emr_time2year(SEXP, SEXP);
extern SEXP C_emr_date2time(SEXP, SEXP);
extern SEXP emr_track_mv(SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_track_rm(SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_track_info(SEXP, SEXP);
extern SEXP emr_track_ids(SEXP, SEXP);
extern SEXP emr_track_unique(SEXP, SEXP);
extern SEXP emr_track_percentile(SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_get_tracks_attrs(SEXP, SEXP, SEXP);
extern SEXP emr_set_track_attr(SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_lock_file(SEXP);
extern SEXP emr_track_change_var(SEXP, SEXP, SEXP, SEXP);
extern SEXP emr_unlock_file(SEXP);
extern SEXP emr_replace_file(SEXP, SEXP);
extern SEXP emr_track_dbs(SEXP, SEXP);
extern SEXP emr_track_db(SEXP, SEXP);
extern SEXP emr_track_create(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP,
                             SEXP, SEXP, SEXP);
extern SEXP C_emr_annotate(SEXP, SEXP, SEXP);
extern SEXP emr_check_vtrack(SEXP, SEXP, SEXP);
extern SEXP emr_check_vtrack_attr_src(SEXP, SEXP);
extern SEXP emr_check_vtrack_attr_func(SEXP, SEXP);
extern SEXP emr_check_vtrack_attr_time_shift(SEXP, SEXP);
extern SEXP emr_check_vtrack_attr_id_map(SEXP, SEXP);
extern SEXP emr_check_vtrack_attr_filter(SEXP, SEXP);
}

// What R calls: the function through Naryn::call
template <class F, F func> struct Entry;

template <class... Args, SEXP (*func)(Args...)> struct Entry<SEXP (*)(Args...), func> {
    static SEXP call(Args... args) {
        auto run = [&]() { return func(args...); };
        return Naryn::call([](void *data) { return (*(decltype(run) *)data)(); }, &run);
    }
};

#define ENTRY(func) (DL_FUNC) &Entry<decltype(&func), &func>::call

static const R_CallMethodDef CallEntries[] = {
    {"emr_covariance", ENTRY(emr_covariance), 10},
    {"emr_dbinit", ENTRY(emr_dbinit), 4},
    {"emr_dbreload", ENTRY(emr_dbreload), 1},
    {"emr_dbunload", ENTRY(emr_dbunload), 1},
    {"emr_db_subset", ENTRY(emr_db_subset), 4},
    {"emr_db_subset_ids", ENTRY(emr_db_subset_ids), 1},
    {"emr_db_subset_info", ENTRY(emr_db_subset_info), 1},
    {"emr_track_exists", ENTRY(emr_track_exists), 3},
    {"emr_logical_track_exists", ENTRY(emr_logical_track_exists), 2},
    {"emr_track_names", ENTRY(emr_track_names), 1},
    {"emr_track_db_names", ENTRY(emr_track_db_names), 2},
    {"emr_logical_track_names", ENTRY(emr_logical_track_names), 1},
    {"C_emr_dist", ENTRY(C_emr_dist), 10},
    {"C_emr_extract", ENTRY(C_emr_extract), 10},
    {"emr_ids_dist", ENTRY(emr_ids_dist), 3},
    {"emr_ids_dist_with_iterator", ENTRY(emr_ids_dist_with_iterator), 6},
    {"emr_ids_vals_dist", ENTRY(emr_ids_vals_dist), 6},
    {"emr_import", ENTRY(emr_import), 8},
    {"emr_check_named_filter", ENTRY(emr_check_named_filter), 3},
    {"emr_check_filter_attr_src", ENTRY(emr_check_filter_attr_src), 2},
    {"emr_check_filter_attr_time_shift",
     ENTRY(emr_check_filter_attr_time_shift), 2},
    {"emr_check_filter_attr_expiration",
     ENTRY(emr_check_filter_attr_expiration), 2},
    {"emr_create_logical", ENTRY(emr_create_logical), 4},
    {"emr_remove_logical", ENTRY(emr_remove_logical), 4},
    {"update_logical_tracks_file", ENTRY(update_logical_tracks_file), 2},
    {"logical_track_vtrack", ENTRY(logical_track_vtrack), 2},
    {"emr_is_logical", ENTRY(emr_is_logical), 2},
    {"emr_logical_track_info", ENTRY(emr_logical_track_info), 2},
    {"emr_expr_logical_tracks", ENTRY(emr_expr_logical_tracks), 2},
    {"emr_expr_physical_tracks", ENTRY(emr_expr_physical_tracks), 2},
    {"emr_expr_virtual_tracks", ENTRY(emr_expr_virtual_tracks), 2},
    {"emr_ltrack_dependencies", ENTRY(emr_ltrack_dependencies), 2},
    {"emr_logical_track_user_info", ENTRY(emr_logical_track_user_info), 9},
    {"C_emr_quantiles", ENTRY(C_emr_quantiles), 8},
    {"C_emr_screen", ENTRY(C_emr_screen), 8},
    {"C_emr_summary", ENTRY(C_emr_summary), 7},    
    {"C_emr_time2hour", ENTRY(C_emr_time2hour), 2},
    {"C_emr_time2dayofmonth", ENTRY(C_emr_time2dayofmonth), 2},
    {"C_emr_time2month", ENTRY(C_emr_time2month), 2},
    {"C_emr_time2year", ENTRY(C_emr_time2year), 2},
    {"C_emr_date2time", ENTRY(C_emr_date2time), 2},
    {"emr_track_mv", ENTRY(emr_track_mv), 4},
    {"emr_track_rm", ENTRY(emr_track_rm), 4},
    {"emr_track_info", ENTRY(emr_track_info), 2},
    {"emr_track_ids", ENTRY(emr_track_ids), 2},
    {"emr_track_unique", ENTRY(emr_track_unique), 2},
    {"emr_track_percentile", ENTRY(emr_track_percentile), 4},
    {"emr_get_tracks_attrs", ENTRY(emr_get_tracks_attrs), 3},
    {"emr_set_track_attr", ENTRY(emr_set_track_attr), 4},
    {"emr_lock_file", ENTRY(emr_lock_file), 1},
    {"emr_track_change_var", ENTRY(emr_track_change_var), 4},
    {"emr_unlock_file", ENTRY(emr_unlock_file), 1},
    {"emr_replace_file", ENTRY(emr_replace_file), 2},
    {"emr_track_dbs", ENTRY(emr_track_dbs), 2},
    {"emr_track_db", ENTRY(emr_track_db), 2},
    {"emr_track_create", ENTRY(emr_track_create), 11},
    {"C_emr_annotate", ENTRY(C_emr_annotate), 3},
    {"emr_check_vtrack", ENTRY(emr_check_vtrack), 3},
    {"emr_check_vtrack_attr_src", ENTRY(emr_check_vtrack_attr_src), 2},
    {"emr_check_vtrack_attr_func", ENTRY(emr_check_vtrack_attr_func), 2},
    {"emr_check_vtrack_attr_time_shift",
     ENTRY(emr_check_vtrack_attr_time_shift), 2},
    {"emr_check_vtrack_attr_id_map", ENTRY(emr_check_vtrack_attr_id_map), 2},
    {"emr_check_vtrack_attr_filter", ENTRY(emr_check_vtrack_attr_filter), 2},
    {NULL, NULL, 0}};

// R looks the function up by its C name
extern "C" void R_init_naryn(DllInfo *dll) {
    R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
}
