#include <Rcpp.h>
#include <cmath>
#include <vector>

using namespace Rcpp;

/**
 * @title Fitofisionomias: majority vote with precedence over the years
 *
 * @description Cerrado SPEC, spec/FITOFISIONOMIAS.md. Votes for the natural
 *              class each year holds; the most votes win; a tie goes to the
 *              class of `ref_col` if it is one of the tied, else to
 *              `precedence`.
 *
 * @param data NumericMatrix, one column per year (NA is NoData).
 * @param natural_classes IntegerVector, the natural classes.
 * @param precedence IntegerVector, tie order, highest first.
 * @param ref_col Integer, 0-based column of the reference year.
 * @param nodata_value Double, NoData of the output.
 * @returns NumericVector with the winner per pixel.
 *
 * @keywords internal
 */
// [[Rcpp::export]]
NumericVector C_trajectory_majority_precedence(NumericMatrix data,
                                               IntegerVector natural_classes,
                                               IntegerVector precedence,
                                               int ref_col,
                                               double nodata_value) {
    // This rule is defined (Cerrado SPEC, spec/FITOFISIONOMIAS.md of restore-plus-cerrado) as:
    // > for each pixel, over a fixed set of years, vote for the natural
    // > class (out of `natural_classes`) each year holds; the class with
    // > the most votes wins. On a tie, the value of `ref_col` wins if it is
    // > one of the tied classes. Otherwise `precedence` (listed
    // > highest-precedence first) breaks the tie among the classes tied at
    // > the maximum. A pixel with zero votes for every class stays
    // > 0; a pixel whose reference-year value is `nodata_value` stays
    // > `nodata_value`, regardless of any vote.
    int npixel = data.nrow();
    int nyear = data.ncol();
    int nclass = natural_classes.size();

    NumericVector out(npixel);

    for (int i = 0; i < npixel; i++) {
        double ref_val = data(i, ref_col);

        // R reads a NoData-tagged source pixel as NA (NaN at the C++
        // level), not as the literal `nodata_value`, so a plain `==` check
        // never catches it: NaN compares unequal to everything, including
        // itself.
        if (std::isnan(ref_val) || ref_val == nodata_value) {
            out[i] = nodata_value;
            continue;
        }

        std::vector<int> votes(nclass, 0);
        for (int j = 0; j < nyear; j++) {
            double v = data(i, j);
            for (int k = 0; k < nclass; k++) {
                if (v == natural_classes[k]) {
                    votes[k]++;
                    break;
                }
            }
        }

        int max_votes = 0;
        for (int k = 0; k < nclass; k++) {
            if (votes[k] > max_votes) max_votes = votes[k];
        }

        if (max_votes == 0) {
            out[i] = 0;
            continue;
        }

        int tie_count = 0;
        for (int k = 0; k < nclass; k++) {
            if (votes[k] == max_votes) tie_count++;
        }

        if (tie_count == 1) {
            for (int k = 0; k < nclass; k++) {
                if (votes[k] == max_votes) {
                    out[i] = natural_classes[k];
                    break;
                }
            }
            continue;
        }

        // Tie. The reference year wins when its class is one of the tied.
        bool ref_is_natural = false;
        for (int k = 0; k < nclass; k++) {
            if (natural_classes[k] == static_cast<int>(ref_val) && votes[k] == max_votes) {
                ref_is_natural = true;
                break;
            }
        }
        if (ref_is_natural) {
            out[i] = ref_val;
            continue;
        }

        // Tie, reference year not natural: fixed precedence order, first
        // class (in that order) actually tied at the maximum wins.
        double winner = 0;
        for (int p = 0; p < precedence.size() && winner == 0; p++) {
            for (int k = 0; k < nclass; k++) {
                if (natural_classes[k] == precedence[p] && votes[k] == max_votes) {
                    winner = precedence[p];
                    break;
                }
            }
        }
        out[i] = winner;
    }

    return out;
}
