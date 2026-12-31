#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

// Typedef for any Fortran routine matching the standard 8-input
typedef void (*stand_attr_fn)(const double *, const double *, const double *,
                              const int *, const double *, const double *,
                              const double *, const double *, const int *,
                              double *);

static inline SEXP call_stand_attr(stand_attr_fn fn,
                                   SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
                                   SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  int ntree = LENGTH(expf_s);
  double dmin = REAL(dmin_s)[0];
  double dmax = REAL(dmax_s)[0];
  double hmin = REAL(hmin_s)[0];
  double hmax = REAL(hmax_s)[0];
  double out  = 0.0;

  fn(REAL(dbh_s), REAL(expf_s), REAL(ht_s), INTEGER(species_s),
     &dmin, &dmax, &hmin, &hmax, &ntree, &out);

  return ScalarReal(out);
}

// --- BA ---

//Declare the Fortran bind(c) subroutine
void ba_c(const double *dbh, const double *expf, const double *ht,
          const int *species, const double *dmin, const double *dmax,
          const double *hmin, const double *hmax, const int *ntree,
          double *ba_);

//C wrapper called for ba
SEXP C_ba(SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
          SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(ba_c, dbh_s, expf_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// --- TPA ---

void tpa_c(const double *dbh, const double *expf, const double *ht,
           const int *species, const double *dmin, const double *dmax,
           const double *hmin, const double *hmax, const int *ntree,
           double *tpa_);

// C wrapper for tpa
SEXP C_tpa(SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
           SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(tpa_c, dbh_s, expf_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// --- QMD ---

//Forward declaration
void qmd_c(const double *dbh, const double *expf, const double *ht,
           const int *species, const double *dmin, const double *dmax,
           const double *hmin, const double *hmax, const int *ntree,
           double *qmd_);

//C wrapper for qmd
SEXP C_qmd(SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
           SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(qmd_c, dbh_s, expf_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// --- GMD ---

//Forward declaration
void gmd_c(const double *dbh, const double *expf, const double *ht,
           const int *species, const double *dmin, const double *dmax,
           const double *hmin, const double *hmax, const int *ntree,
           double *gmd_);

//C wrapper for gmd
SEXP C_gmd(SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
           SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(gmd_c, dbh_s, expf_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// --- Lorey Diameter ---

// Forward declaration
void lorey_dia_c(const double *dbh, const double *expf, const double *ht,
                 const int *species, const double *dmin, const double *dmax,
                 const double *hmin, const double *hmax, const int *ntree,
                 double *lorey_dia_);

// C wrapper for lorey_dia
SEXP C_lorey_dia(SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
                 SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(lorey_dia_c, dbh_s, expf_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// --- Top Diameter ---

// Forward declaration
void top_dia_c(const double *dbh, const int *sorted_idx, const double *expf,
               const double *top_tpa, const double *top_per, const int *dia_type,
               const int *ntree, double *top_dia_);

// C wrapper for top_dia (6 arguments from R)
SEXP C_top_dia(SEXP dbh_s, SEXP sorted_idx_s, SEXP expf_s,
               SEXP top_tpa_s, SEXP top_per_s, SEXP dia_type_s) {
  int ntree = LENGTH(expf_s);

  const double *dbh        = REAL(dbh_s);
  const int *sorted_idx    = INTEGER(sorted_idx_s);
  const double *expf       = REAL(expf_s);
  double top_tpa           = REAL(top_tpa_s)[0];
  double top_per           = REAL(top_per_s)[0];
  int dia_type             = INTEGER(dia_type_s)[0];
  double top_dia_out       = 0.0;

  top_dia_c(dbh, sorted_idx, expf, &top_tpa, &top_per, &dia_type, &ntree, &top_dia_out);

  return ScalarReal(top_dia_out);
}

// --- RSDI Stage ---

// Forward declaration
void rsdi_stage_c(const double *dbh, const double *expf, const double *ht,
                  const int *species, const double *dmin, const double *dmax,
                  const double *hmin, const double *hmax, const int *ntree,
                  double *rsdi_);

// C wrapper for rsdi_stage
SEXP C_rsdi_stage(SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
                  SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(rsdi_stage_c, dbh_s, expf_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// --- ZSDI ---

// Forward declaration
void zsdi_c(const double *dbh, const double *expf, const double *ht,
            const int *species, const double *dmin, const double *dmax,
            const double *hmin, const double *hmax, const int *ntree,
            double *zsdi_);

// C wrapper for zsdi
SEXP C_zsdi(SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
            SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(zsdi_c, dbh_s, expf_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// --- Canopy Cover Percent (cc) ---

// Forward declaration
void cc_c(const double *crwidth, const double *dbh, const double *expf,
          const double *ht, const int *species, const double *dmin,
          const double *dmax, const double *hmin, const double *hmax,
          const int *ntree, double *cc_);

// C wrapper for cc (9 arguments from R)
SEXP C_cc(SEXP crwidth_s, SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
          SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  int ntree = LENGTH(expf_s);

  const double *crwidth = REAL(crwidth_s);
  const double *dbh     = REAL(dbh_s);
  const double *expf    = REAL(expf_s);
  const double *ht      = REAL(ht_s);
  const int *species    = INTEGER(species_s);

  double dmin = REAL(dmin_s)[0];
  double dmax = REAL(dmax_s)[0];
  double hmin = REAL(hmin_s)[0];
  double hmax = REAL(hmax_s)[0];

  double cc_out = 0.0;

  cc_c(crwidth, dbh, expf, ht, species, &dmin, &dmax, &hmin, &hmax, &ntree, &cc_out);

  return ScalarReal(cc_out);
}

// --- Lorey Height ---

// Forward declaration
void lorey_ht_c(const double *dbh, const double *expf, const double *ht,
                const int *species, const double *dmin, const double *dmax,
                const double *hmin, const double *hmax, const int *ntree,
                double *lorey_ht_);

// C wrapper for lorey_ht
SEXP C_lorey_ht(SEXP dbh_s, SEXP expf_s, SEXP ht_s, SEXP species_s,
                SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(lorey_ht_c, dbh_s, expf_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// --- Top Height ---

// Forward declaration
void top_ht_c(const double *dbh, const int *sorted_idx, const double *expf, 
              const double *ht, const double *top_tpa, const double *top_per, 
              const int *ht_type, const int *ntree, double *top_ht_);

// C wrapper for top_ht (7 arguments from R)
SEXP C_top_ht(SEXP dbh_s, SEXP sorted_idx_s, SEXP expf_s, SEXP ht_s,
              SEXP top_tpa_s, SEXP top_per_s, SEXP ht_type_s) {
  int ntree = LENGTH(expf_s);

  const double *dbh     = REAL(dbh_s);
  const int *sorted_idx = INTEGER(sorted_idx_s);
  const double *expf    = REAL(expf_s);
  const double *ht      = REAL(ht_s);
  double top_tpa        = REAL(top_tpa_s)[0];
  double top_per        = REAL(top_per_s)[0];
  int ht_type           = INTEGER(ht_type_s)[0];
  double top_ht_out     = 0.0;

  top_ht_c(dbh, sorted_idx, expf, ht, &top_tpa, &top_per, &ht_type, &ntree, &top_ht_out);

  return ScalarReal(top_ht_out);
}

// --- BAL ---

// Forward declaration
void bal_c(const double *dbh, const int *sorted_idx, const double *expf,
           const int *ties, const int *ntree, double *bal_arr);

// C wrapper for bal (4 arguments from R, returns a double vector of length ntree)
SEXP C_bal(SEXP dbh_s, SEXP sorted_idx_s, SEXP expf_s, SEXP ties_s) {
  int ntree = LENGTH(expf_s);

  const double *dbh     = REAL(dbh_s);
  const int *sorted_idx = INTEGER(sorted_idx_s);
  const double *expf    = REAL(expf_s);
  int ties              = INTEGER(ties_s)[0];

  // Allocate output vector in R memory
  SEXP bal_out_s = PROTECT(allocVector(REALSXP, ntree));
  double *bal_out = REAL(bal_out_s);

  bal_c(dbh, sorted_idx, expf, &ties, &ntree, bal_out);

  UNPROTECT(1);
  return bal_out_s;
}

// --- Expand Attribute ---

// Forward declaration
void expand_attr_c(const double *attr, const double *expf, const double *dbh,
                   const double *ht, const int *species, const double *dmin,
                   const double *dmax, const double *hmin, const double *hmax,
                   const int *ntree, double *expand_attr_);

// C wrapper for expand_attr (9 arguments from R)
SEXP C_expand_attr(SEXP attr_s, SEXP expf_s, SEXP dbh_s, SEXP ht_s, SEXP species_s,
                   SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  int ntree = LENGTH(expf_s);

  const double *attr  = REAL(attr_s);
  const double *expf  = REAL(expf_s);
  const double *dbh   = REAL(dbh_s);
  const double *ht    = REAL(ht_s);
  const int *species  = INTEGER(species_s);

  double dmin = REAL(dmin_s)[0];
  double dmax = REAL(dmax_s)[0];
  double hmin = REAL(hmin_s)[0];
  double hmax = REAL(hmax_s)[0];

  double expand_attr_out = 0.0;

  expand_attr_c(attr, expf, dbh, ht, species, &dmin, &dmax, &hmin, &hmax,
                &ntree, &expand_attr_out);

  return ScalarReal(expand_attr_out);
}

// --- Mean Attribute ---

// Forward declaration
void mean_attr_c(const double *attr, const double *weight, const double *dbh,
                 const double *ht, const int *species, const double *dmin,
                 const double *dmax, const double *hmin, const double *hmax,
                 const int *ntree, double *mean_attr_);

// C wrapper for mean_attr (9 arguments from R)
SEXP C_mean_attr(SEXP attr_s, SEXP weight_s, SEXP dbh_s, SEXP ht_s, SEXP species_s,
                 SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  int ntree = LENGTH(attr_s);

  const double *attr   = REAL(attr_s);
  const double *weight = REAL(weight_s);
  const double *dbh    = REAL(dbh_s);
  const double *ht     = REAL(ht_s);
  const int *species   = INTEGER(species_s);

  double dmin = REAL(dmin_s)[0];
  double dmax = REAL(dmax_s)[0];
  double hmin = REAL(hmin_s)[0];
  double hmax = REAL(hmax_s)[0];

  double mean_attr_out = 0.0;

  mean_attr_c(attr, weight, dbh, ht, species, &dmin, &dmax, &hmin, &hmax,
              &ntree, &mean_attr_out);

  return ScalarReal(mean_attr_out);
}

// --- Count Records ---

// Forward declaration
void count_rec_c(const double *dbh, const double *ht, const int *species,
                 const double *dmin, const double *dmax, const double *hmin,
                 const double *hmax, const int *ntree, double *count_);

// C wrapper for count_rec (7 arguments from R)
SEXP C_count_rec(SEXP dbh_s, SEXP ht_s, SEXP species_s,
                 SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  int ntree = LENGTH(dbh_s);

  const double *dbh  = REAL(dbh_s);
  const double *ht   = REAL(ht_s);
  const int *species = INTEGER(species_s);

  double dmin = REAL(dmin_s)[0];
  double dmax = REAL(dmax_s)[0];
  double hmin = REAL(hmin_s)[0];
  double hmax = REAL(hmax_s)[0];

  double count_out = 0.0;

  count_rec_c(dbh, ht, species, &dmin, &dmax, &hmin, &hmax, &ntree, &count_out);

  return ScalarReal(count_out);
}

// --- Min Attribute (min_attr) ---

// Forward declaration
void min_attr_c(const double *attr, const double *dbh, const double *ht,
                const int *species, const double *dmin, const double *dmax,
                const double *hmin, const double *hmax, const int *ntree,
                double *min_attr_);

// C wrapper for min_attr (8 arguments from R)
SEXP C_min_attr(SEXP attr_s, SEXP dbh_s, SEXP ht_s, SEXP species_s,
                SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(min_attr_c, attr_s, dbh_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// --- Max Attribute (max_attr) ---

// Forward declaration
void max_attr_c(const double *attr, const double *dbh, const double *ht,
                const int *species, const double *dmin, const double *dmax,
                const double *hmin, const double *hmax, const int *ntree,
                double *max_attr_);

// C wrapper for max_attr (8 arguments from R)
SEXP C_max_attr(SEXP attr_s, SEXP dbh_s, SEXP ht_s, SEXP species_s,
                SEXP dmin_s, SEXP dmax_s, SEXP hmin_s, SEXP hmax_s) {
  return call_stand_attr(max_attr_c, attr_s, dbh_s, ht_s, species_s,
                         dmin_s, dmax_s, hmin_s, hmax_s);
}

// Registration table for .Call() symbols
static const R_CallMethodDef CallEntries[] = {
  {"C_ba",          (DL_FUNC) &C_ba,          8},
  {"C_tpa",         (DL_FUNC) &C_tpa,         8},
  {"C_qmd",         (DL_FUNC) &C_qmd,         8},
  {"C_gmd",         (DL_FUNC) &C_gmd,         8},
  {"C_lorey_dia",   (DL_FUNC) &C_lorey_dia,   8},
  {"C_top_dia",     (DL_FUNC) &C_top_dia,     6},
  {"C_rsdi_stage",  (DL_FUNC) &C_rsdi_stage,  8},
  {"C_zsdi",        (DL_FUNC) &C_zsdi,        8},
  {"C_cc",          (DL_FUNC) &C_cc,          9},
  {"C_lorey_ht",    (DL_FUNC) &C_lorey_ht,    8},
  {"C_top_ht",      (DL_FUNC) &C_top_ht,      7},
  {"C_bal",         (DL_FUNC) &C_bal,         4},
  {"C_expand_attr", (DL_FUNC) &C_expand_attr, 9},
  {"C_mean_attr",   (DL_FUNC) &C_mean_attr,   9},
  {"C_count_rec",   (DL_FUNC) &C_count_rec,   7},
  {"C_min_attr",    (DL_FUNC) &C_min_attr,    8},
  {"C_max_attr",    (DL_FUNC) &C_max_attr,    8},
  {NULL, NULL, 0}
};

// Package initialization hook called when fvstools loads
void R_init_fvstools(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}