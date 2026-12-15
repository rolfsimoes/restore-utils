#include <Rcpp.h>
#include <cmath>

using namespace Rcpp;

// NoData (NaN) equals NoData, as 255 equals 255 in the reference expression
static inline bool same(double a, double b) {
    return (std::isnan(a) && std::isnan(b)) || a == b;
}

static inline bool in_set(double x, const IntegerVector& set) {
    for (int k = 0; k < set.size(); k++) {
        if (x == set[k]) return true;
    }
    return false;
}

/**
 * @title Temporal filter of the annual maps (Cerrado SPEC, section 9.1)
 *
 * @description 9.1.1: an isolated Secondary pixel becomes what its
 *              neighbours agree on, or Pasture if they differ and one is
 *              Pasture. 9.1.2 (`crop_gap`): Pasture or another crop between
 *              two years of the same crop becomes that crop. NoData equals
 *              NoData.
 *
 * @param data NumericMatrix, the years present, in order (NA is NoData).
 * @param secondary_classes IntegerVector, the Secondary classes.
 * @param pasture_class Integer, the Pasture class.
 * @param crop_classes IntegerVector, the crop classes of 9.1.2.
 * @param has_prev,has_next Logical, which neighbours `data` holds.
 * @param crop_gap Logical, apply 9.1.2.
 * @returns NumericVector with the filtered year.
 *
 * @keywords internal
 */
// [[Rcpp::export]]
NumericVector C_trajectory_temporal_filter(NumericMatrix data,
                                           IntegerVector secondary_classes,
                                           int pasture_class,
                                           IntegerVector crop_classes,
                                           bool has_prev,
                                           bool has_next,
                                           bool crop_gap) {
    // Cerrado SPEC section 9.1. `data` holds the years present, in order:
    //   has_prev && has_next: Y(N-1), Y(N), Y(N+1)
    //   has_prev only:        Y(N-1), Y(N)
    //   has_next only:        Y(N), Y(N+1)
    // Edge years only turn Secondary into Pasture off the one neighbour;
    // 9.1.2 (crop_gap) needs both neighbours.
    int npixel = data.nrow();
    int cur_col = has_prev ? 1 : 0;
    NumericVector out(npixel);

    for (int i = 0; i < npixel; i++) {
        double cur = data(i, cur_col);
        out[i] = cur;
        bool is_sec = in_set(cur, secondary_classes);

        if (has_prev && has_next) {
            double prev = data(i, 0);
            double nxt = data(i, 2);
            if (is_sec && !same(cur, prev) && !same(cur, nxt)) {
                if (same(prev, nxt)) {
                    out[i] = prev;
                } else if (prev == pasture_class || nxt == pasture_class) {
                    out[i] = pasture_class;
                }
            } else if (crop_gap && same(prev, nxt) && in_set(prev, crop_classes) &&
                       (cur == pasture_class ||
                        (in_set(cur, crop_classes) && !same(cur, prev)))) {
                out[i] = prev;
            }
        } else if (has_prev) {
            if (is_sec && data(i, 0) == pasture_class) out[i] = pasture_class;
        } else {
            if (is_sec && data(i, 1) == pasture_class) out[i] = pasture_class;
        }
    }
    return out;
}
