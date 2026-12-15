#include <Rcpp.h>
#include <cmath>

using namespace Rcpp;

/**
 * @title One step of the backward crop cascade (Cerrado SPEC, section 2.1.1)
 *
 * @description S_c(N) = (raw == cls) | (Exp > t & S_c(N+1)), and 0 where
 *              raw is NoData. Exp and t are compared in single precision,
 *              as Exp comes from a Float32 raster.
 *
 * @param raw NumericVector, the LULCBR of year N (NA is NoData).
 * @param e NumericVector, Exp of class `cls` in year N (NA is NoData).
 * @param s_next NumericVector, S_c(N+1) as 0 or 1.
 * @param cls Integer, the LULCBR code of the crop class.
 * @param t Double, the threshold of Exp.
 * @returns IntegerVector with S_c(N) as 0 or 1.
 *
 * @keywords internal
 */
// [[Rcpp::export]]
IntegerVector C_crop_cascade_step(NumericVector raw, NumericVector e,
                                  NumericVector s_next, int cls, double t) {
    int npixel = raw.size();
    if (e.size() != npixel || s_next.size() != npixel) {
        stop("raw, e and s_next must have the same length");
    }
    float tf = static_cast<float>(t);
    IntegerVector out(npixel);

    for (int i = 0; i < npixel; i++) {
        if (std::isnan(raw[i])) {
            out[i] = 0;
        } else if (raw[i] == cls) {
            out[i] = 1;
        } else {
            // a NaN Exp (NoData) is never above t
            float ef = static_cast<float>(e[i]);
            out[i] = (ef > tf && s_next[i] == 1) ? 1 : 0;
        }
    }
    return out;
}

/**
 * @title The corrected LULCBR of one year (Cerrado SPEC, section 2.1.1)
 *
 * @description A pixel that is NoData or one of `classes` keeps its value.
 *              Another pixel takes the class whose S is set with the largest
 *              Exp, if that Exp is above 0; ties go to the first column.
 *
 * @param raw NumericVector, the LULCBR of year N (NA is NoData).
 * @param s NumericMatrix, S_c(N) per class, one column per class.
 * @param e NumericMatrix, Exp of each class in year N, same columns as `s`.
 * @param classes IntegerVector, the crop codes in the tie order.
 * @returns NumericVector with the corrected class (NA is NoData).
 *
 * @keywords internal
 */
// [[Rcpp::export]]
NumericVector C_crop_correction_map(NumericVector raw, NumericMatrix s,
                                    NumericMatrix e, IntegerVector classes) {
    int npixel = raw.size();
    int nclass = classes.size();
    if (s.nrow() != npixel || e.nrow() != npixel ||
        s.ncol() != nclass || e.ncol() != nclass) {
        stop("s and e must have one row per pixel and one column per class");
    }
    NumericVector out = clone(raw);

    for (int i = 0; i < npixel; i++) {
        double v = raw[i];
        if (std::isnan(v)) continue;
        bool is_crop = false;
        for (int j = 0; j < nclass; j++) {
            if (v == classes[j]) { is_crop = true; break; }
        }
        if (is_crop) continue;
        // strictly greater keeps the first column on a tie and needs Exp above 0
        float best = 0.0f;
        int won = -1;
        for (int j = 0; j < nclass; j++) {
            if (s(i, j) != 1) continue;
            float ej = static_cast<float>(e(i, j));
            if (ej > best) { best = ej; won = j; }
        }
        if (won >= 0) out[i] = classes[won];
    }
    return out;
}
