#include <cmath>
#ifndef R_NO_REMAP
#  define R_NO_REMAP
#endif
#include <R.h>
#include <Rinternals.h>

#ifdef length
#undef length
#endif
#ifdef error
#undef error
#endif

#include "BinsManager.h"
#include "naryn.h"
#include "NRTrackExpressionScanner.h"

// Statistics of the pairs in which both x and y are not NaN. The sums of the products are of the differences from
// the running means (Welford's algorithm): unlike sum(x*y) they do not lose precision when the means are large.
struct PairStat {
    void add(double x, double y) {
        ++n;
        sum_x += x;
        sum_y += y;

        double diff_x = x - mean_x;
        double diff_y = y - mean_y;

        mean_x += diff_x / n;
        mean_y += diff_y / n;
        sum_xx += diff_x * (x - mean_x);
        sum_yy += diff_y * (y - mean_y);
        sum_xy += diff_x * (y - mean_y);
    }

    double n {0};
    double sum_x {0};
    double sum_y {0};
    double mean_x {0};
    double mean_y {0};
    double sum_xx {0};
    double sum_yy {0};
    double sum_xy {0};
};

typedef vector<vector<PairStat>> PairStatMatrix;

extern "C" {

SEXP emr_covariance(SEXP _exprs, SEXP _breaks, SEXP _include_lowest, SEXP _right, SEXP _stime, SEXP _etime, SEXP _iterator_policy, SEXP _keepref, SEXP _filter, SEXP _envir)
{
	try {
        Naryn naryn(_envir);

        enum { N, AVG, VAR, COV, COR, NUM_STATS };

        const char *STAT_NAMES[NUM_STATS] = { "n", "e", "var", "cov", "cor" };

		if (!Rf_isString(_exprs) || Rf_length(_exprs) < 1)
			verror("Track expressions argument must be a vector of strings");

        unsigned num_exprs = (unsigned)Rf_length(_exprs);
        unsigned num_breaks_exprs = (unsigned)Rf_length(_breaks);
        unsigned num_cov_exprs = num_exprs - num_breaks_exprs;

        if (num_cov_exprs < 1)
            verror("cor.exprs list is empty");

        NRTrackExprScanner scanner;
        scanner.begin(_exprs, NRTrackExprScanner::REAL_T, _stime, _etime, _iterator_policy, _keepref, _filter);

        BinsManager bins_manager(_breaks, _include_lowest, _right, &scanner.get_track_exprs(), &scanner.get_expr_vars());

        if (bins_manager.get_num_bin_finders() != num_breaks_exprs)
            verror("Number of breaks sets must be equal to the number of tracks used");

        unsigned totalbins = bins_manager.get_total_bins();
        uint64_t num_vals = totalbins * num_cov_exprs * num_cov_exprs;
        g_naryn->verify_max_data_size(num_vals, "Result");

        vector<PairStatMatrix> pair_stats(totalbins, PairStatMatrix(num_cov_exprs, vector<PairStat>(num_cov_exprs)));  // only i <= j is used

        vector<uint64_t> distribution(totalbins, 0);
        vector<double> vals(bins_manager.get_num_bin_finders());

        for (; !scanner.isend(); scanner.next()) {
            for (unsigned i = 0; i < num_breaks_exprs; ++i)
                vals[i] = scanner.real(i);

            int index = bins_manager.vals2idx(vals);

            if (index >= 0) {
                for (uint64_t i = 0; i < num_cov_exprs; ++i) {
                    for (uint64_t j = i; j < num_cov_exprs; ++j) {
                        double x = scanner.real(num_breaks_exprs + i);
                        double y = scanner.real(num_breaks_exprs + j);

                        if (!std::isnan(x) && !std::isnan(y))
                            pair_stats[index][i][j].add(x, y);
                    }
                }
            }

            if (index >= 0)
                distribution[index]++;
        }

        // pack the answer
        SEXP answer, dim, dimnames, breaks, stat_names;
        rprotect(answer = RSaneAllocVector(VECSXP, NUM_STATS));

        SEXP rstat[NUM_STATS];
        double *stat[NUM_STATS];

        for (int i = 0; i < NUM_STATS; ++i) {
            rprotect(rstat[i] = RSaneAllocVector(REALSXP, num_vals));
            stat[i] = REAL(rstat[i]);
        }

        for (uint64_t ibin = 0; ibin < totalbins; ++ibin) {
            for (int i = 0; i < (int)num_cov_exprs; ++i) {
                for (int j = 0; j < (int)num_cov_exprs; ++j) {
                    uint64_t idx = ibin + totalbins * i + totalbins * num_cov_exprs * j;

                    const PairStat &pair_stat = pair_stats[ibin][min(i, j)][max(i, j)];

                    stat[N][idx] = pair_stat.n;

                    if (stat[N][idx]) {
                        double cov_xx = pair_stat.sum_xx / pair_stat.n;
                        double cov_yy = pair_stat.sum_yy / pair_stat.n;

                        stat[AVG][idx] = (i <= j ? pair_stat.sum_x : pair_stat.sum_y) / pair_stat.n;
                        stat[VAR][idx] = i <= j ? cov_xx : cov_yy;
                        stat[COV][idx] = pair_stat.sum_xy / pair_stat.n;
                        stat[COR][idx] = stat[COV][idx] / sqrt(cov_xx * cov_yy);
                    } else {
                        stat[AVG][idx] = numeric_limits<double>::quiet_NaN();
                        stat[VAR][idx] = numeric_limits<double>::quiet_NaN();
                        stat[COV][idx] = numeric_limits<double>::quiet_NaN();
                        stat[COR][idx] = numeric_limits<double>::quiet_NaN();
                    }
                }
            }
        }

        rprotect(dim = RSaneAllocVector(INTSXP, num_breaks_exprs + 2));
        rprotect(dimnames = RSaneAllocVector(VECSXP, num_breaks_exprs + 2));
        rprotect(breaks = RSaneAllocVector(VECSXP, num_breaks_exprs));
        bins_manager.set_dims(dim, dimnames, breaks);

        INTEGER(dim)[num_breaks_exprs] = num_cov_exprs;
        INTEGER(dim)[num_breaks_exprs + 1] = num_cov_exprs;

        SEXP dimname[2];
        rprotect(dimname[0] = RSaneAllocVector(STRSXP, num_cov_exprs));
        rprotect(dimname[1] = RSaneAllocVector(STRSXP, num_cov_exprs));

        for (int i = 0; i < (int)num_cov_exprs; i++) {
            SET_STRING_ELT(dimname[0], i, STRING_ELT(_exprs, num_breaks_exprs + i));
            SET_STRING_ELT(dimname[1], i, STRING_ELT(_exprs, num_breaks_exprs + i));
        }
        SET_VECTOR_ELT(dimnames, num_breaks_exprs, dimname[0]);
        SET_VECTOR_ELT(dimnames, num_breaks_exprs + 1, dimname[1]);

        for (int i = 0; i < NUM_STATS; ++i) {
            Rf_setAttrib(rstat[i], R_DimSymbol, dim);
            Rf_setAttrib(rstat[i], R_DimNamesSymbol, dimnames);
            SET_VECTOR_ELT(answer, i, rstat[i]);
        }

        Rf_setAttrib(answer, Rf_install("breaks"), breaks);

        rprotect(stat_names = RSaneAllocVector(STRSXP, NUM_STATS));
        for (int i = 0; i < NUM_STATS; i++)
            SET_STRING_ELT(stat_names, i, Rf_mkChar(STAT_NAMES[i]));
        Rf_setAttrib(answer, R_NamesSymbol, stat_names);

        rreturn(answer);
	} catch (TGLException &e) {
		rerror("%s", e.msg());
    } catch (const bad_alloc &e) {
        rerror("Out of memory");
    }
	rreturn(R_NilValue);
}

}

