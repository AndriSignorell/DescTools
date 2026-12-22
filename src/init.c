#include <R.h>
#include <Rinternals.h>
#include <stdlib.h> // for NULL
#include <R_ext/Rdynload.h>

/*
The following symbols/expressions for .NAME have been omitted

_DescTools_compute_GCD
_DescTools_compute_LCM
_DescTools_n_pow_sum
_DescTools_conv_DecToBin
_DescTools_top_n
_DescTools_bottom_n
_DescTools_top_i
_DescTools_bottom_i

Most likely possible values need to be added below.
*/

/* FIXME:
Check these declarations against the C/Fortran source code.
*/

/* .C calls */
extern void ADprobApproxInf(double *a, int *na, double *prob);
extern void ADprobExactInf(double *a, int *na, double *prob);
extern void ADprobN(double *a, int *na, int *nsample, double *prob);
extern void ADtestR(double *x, int *n, double *adstat, double *pvalue);
extern void roman2int(char** str, int* nchar, int* retval);
extern void wgt_himed(double *x, int *n, double *w, double *res);
extern void wgt_himed_i(double *x, int *n, int *iw, double *res);

/* .Call calls */
extern SEXP _DescTools_divs(SEXP);
extern SEXP _DescTools_bottom_i(SEXP, SEXP);
extern SEXP _DescTools_bottom_n(SEXP, SEXP);
extern SEXP _DescTools_compute_GCD(SEXP, SEXP);
extern SEXP _DescTools_compute_LCM(SEXP, SEXP);
extern SEXP _DescTools_conv_DecToBin(SEXP);
extern SEXP _DescTools_n_pow_sum(SEXP);
extern SEXP _DescTools_top_i(SEXP, SEXP);
extern SEXP _DescTools_top_n(SEXP, SEXP);
extern SEXP between_num_(SEXP, SEXP, SEXP);
extern SEXP between_num_l(SEXP, SEXP, SEXP);
extern SEXP between_num_lm(SEXP, SEXP, SEXP);
extern SEXP between_num_lr(SEXP, SEXP, SEXP);
extern SEXP between_num_lrm(SEXP, SEXP, SEXP);
extern SEXP between_num_m(SEXP, SEXP, SEXP);
extern SEXP between_num_r(SEXP, SEXP, SEXP);
extern SEXP between_num_rm(SEXP, SEXP, SEXP);
extern SEXP conc(SEXP, SEXP, SEXP, SEXP);
extern SEXP pip(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP isnil(SEXP);
extern SEXP rkurt(SEXP, SEXP);
extern SEXP rkurtw(SEXP, SEXP, SEXP);
extern SEXP rskew(SEXP, SEXP);
extern SEXP rskeww(SEXP, SEXP, SEXP);
extern SEXP tbrm(SEXP, SEXP);
extern SEXP _DescTools_dgompertz_work(SEXP, SEXP, SEXP, SEXP);
extern SEXP _DescTools_pgompertz_work(SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP _DescTools_check_gompertz(SEXP, SEXP);
extern SEXP _DescTools_fastMode(SEXP, SEXP);
extern SEXP _DescTools_fastModeX(SEXP, SEXP);
extern SEXP pKolmogorov2x(SEXP, SEXP);
extern SEXP _DescTools_hlqest(SEXP);
extern SEXP _DescTools_hl2qest(SEXP, SEXP);
extern SEXP _DescTools_tbrm(SEXP, SEXP);
extern SEXP _DescTools_isoWeek(SEXP);
extern SEXP _DescTools_usWeek(SEXP);
extern SEXP _DescTools_isoYear(SEXP);
extern SEXP _DescTools_isoYearweek(SEXP);
extern SEXP _DescTools_usYearweek(SEXP);
extern SEXP _DescTools_usYearmonth(SEXP);
extern SEXP _DescTools_isLeapYearDate(SEXP);
extern SEXP _DescTools_isLeapYearInt(SEXP);
extern SEXP _DescTools_ConDisPairs(SEXP);
extern SEXP _DescTools_ConDisPairsXY(SEXP, SEXP);
extern SEXP _DescTools_formatNum(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP _DescTools_formatDateTime(SEXP, SEXP, SEXP, SEXP);
extern SEXP _DescTools_acceptBin(SEXP, SEXP, SEXP);
extern SEXP _DescTools_binomdiffciMN(SEXP, SEXP, SEXP,SEXP, SEXP, SEXP);
extern SEXP _DescTools_binomdiffciMee(SEXP, SEXP, SEXP,SEXP, SEXP, SEXP);


/* .Fortran calls */
extern void F77_NAME(hoeffd)(void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *, void *);
extern void F77_NAME(jtpdf)(void *, void *, void *, void *, void *, void *);
extern void F77_NAME(pan)(void *, void *, void *, void *, void *);

static const R_CMethodDef CEntries[] = {
  {"ADprobApproxInf", (DL_FUNC) &ADprobApproxInf,  3},
  {"ADprobExactInf",  (DL_FUNC) &ADprobExactInf,   3},
  {"ADprobN",         (DL_FUNC) &ADprobN,          4},
  {"ADtestR",         (DL_FUNC) &ADtestR,          4},
  {"roman2int",       (DL_FUNC) &roman2int,        3},
  {"wgt_himed",       (DL_FUNC) &wgt_himed,        4},
  {"wgt_himed_i",     (DL_FUNC) &wgt_himed_i,      4},
  {NULL, NULL, 0}
};

static const R_CallMethodDef CallEntries[] = {
  {"_DescTools_divs",          (DL_FUNC) &_DescTools_divs,          1},
  {"_DescTools_bottom_i",      (DL_FUNC) &_DescTools_bottom_i,      2},
  {"_DescTools_bottom_n",      (DL_FUNC) &_DescTools_bottom_n,      2},
  {"_DescTools_compute_GCD",   (DL_FUNC) &_DescTools_compute_GCD,   2},
  {"_DescTools_compute_LCM",   (DL_FUNC) &_DescTools_compute_LCM,   2},
  {"_DescTools_conv_DecToBin", (DL_FUNC) &_DescTools_conv_DecToBin, 1},
  {"_DescTools_n_pow_sum",     (DL_FUNC) &_DescTools_n_pow_sum,     1},
  {"_DescTools_top_i",         (DL_FUNC) &_DescTools_top_i,         2},
  {"_DescTools_top_n",         (DL_FUNC) &_DescTools_top_n,         2},
  {"_DescTools_pgompertz_work", (DL_FUNC) &_DescTools_pgompertz_work, 5},
  {"_DescTools_dgompertz_work", (DL_FUNC) &_DescTools_dgompertz_work, 4},
  {"_DescTools_check_gompertz", (DL_FUNC) &_DescTools_check_gompertz, 2},
  {"_DescTools_fastMode",      (DL_FUNC) &_DescTools_fastMode,      2},
  {"_DescTools_fastModeX",     (DL_FUNC) &_DescTools_fastModeX,     2},
  {"_DescTools_tbrm",          (DL_FUNC) &_DescTools_tbrm,          2},
  {"between_num_",             (DL_FUNC) &between_num_,             3},
  {"between_num_l",            (DL_FUNC) &between_num_l,            3},
  {"between_num_lm",           (DL_FUNC) &between_num_lm,           3},
  {"between_num_lr",           (DL_FUNC) &between_num_lr,           3},
  {"between_num_lrm",          (DL_FUNC) &between_num_lrm,          3},
  {"between_num_m",            (DL_FUNC) &between_num_m,            3},
  {"between_num_r",            (DL_FUNC) &between_num_r,            3},
  {"between_num_rm",           (DL_FUNC) &between_num_rm,           3},
  {"conc",                     (DL_FUNC) &conc,                     4},
  {"pip",                      (DL_FUNC) &pip,                      6},
  {"isnil",                    (DL_FUNC) &isnil,                    1},
  {"rkurt",                    (DL_FUNC) &rkurt,                    2},
  {"rkurtw",                   (DL_FUNC) &rkurtw,                   3},
  {"rskew",                    (DL_FUNC) &rskew,                    2},
  {"rskeww",                   (DL_FUNC) &rskeww,                   3},
  {"pKolmogorov2x",            (DL_FUNC) &pKolmogorov2x,            2},
  {"_DescTools_hlqest",        (DL_FUNC) &_DescTools_hlqest,        1},
  {"_DescTools_hl2qest",       (DL_FUNC) &_DescTools_hl2qest,       2},
  {"_DescTools_isoWeek",       (DL_FUNC) &_DescTools_isoWeek,       1},
  {"_DescTools_usWeek",        (DL_FUNC) &_DescTools_usWeek,        1},
  {"_DescTools_isoYear",       (DL_FUNC) &_DescTools_isoYear,       1},
  {"_DescTools_isoYearweek",   (DL_FUNC) &_DescTools_isoYearweek,   1},
  {"_DescTools_usYearweek",    (DL_FUNC) &_DescTools_usYearweek,    1},
  {"_DescTools_usYearmonth",   (DL_FUNC) &_DescTools_usYearmonth,   1},
  {"_DescTools_isLeapYearDate",(DL_FUNC) &_DescTools_isLeapYearDate,1},
  {"_DescTools_isLeapYearInt", (DL_FUNC) &_DescTools_isLeapYearInt, 1},
  {"_DescTools_ConDisPairs",   (DL_FUNC) &_DescTools_ConDisPairs,   1},
  {"_DescTools_ConDisPairsXY", (DL_FUNC) &_DescTools_ConDisPairsXY, 2},
  {"_DescTools_formatNum",     (DL_FUNC) &_DescTools_formatNum,     7},
  {"_DescTools_formatDateTime",(DL_FUNC) &_DescTools_formatDateTime,4},
  {"_DescTools_acceptBin",     (DL_FUNC) &_DescTools_acceptBin,     3},
  {"_DescTools_binomdiffciMN", (DL_FUNC) &_DescTools_binomdiffciMN, 6},
  {"_DescTools_binomdiffciMee",(DL_FUNC) &_DescTools_binomdiffciMee,6},
  {NULL, NULL, 0}
};


static const R_FortranMethodDef FortranEntries[] = {
  {"hoeffd", (DL_FUNC) &F77_NAME(hoeffd), 12},
  {"jtpdf",  (DL_FUNC) &F77_NAME(jtpdf),   6},
  {"pan",    (DL_FUNC) &F77_NAME(pan),     5},
  {NULL, NULL, 0}
};

void R_init_DescTools(DllInfo *dll)
{
  R_registerRoutines(dll, CEntries, CallEntries, FortranEntries, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
