// TOMS 748 from Boost.Math on an R function, to check harness/solvers.R.
//
// Build (needs the BH package for the Boost headers):
//   PKG_CPPFLAGS="-I$(Rscript -e 'cat(system.file("include", package = "BH"))')" \
//     R CMD SHLIB boost_toms748.cpp
//
// .Call("boost_toms748", f, env, a, b, fa, fb, tol) returns the final
// bracket and the number of evaluations of f after the end points. The
// search stops at the rule of solvers.R: width at most 4 * eps * |x| + tol.

#include <cfloat>
#include <cmath>
#include <cstdint>
#include <utility>

#include <boost/math/tools/toms748_solve.hpp>

#include <R.h>
#include <Rinternals.h>

namespace {

int n_eval = 0;

struct RFunction {
  SEXP call;
  SEXP env;
  double operator()(double x) const {
    ++n_eval;
    SEXP sx = PROTECT(Rf_ScalarReal(x));
    SETCADR(call, sx);
    double value = Rf_asReal(Rf_eval(call, env));
    UNPROTECT(1);
    return value;
  }
};

struct WidthTol {
  double tol;
  bool operator()(double a, double b) const {
    double x = std::fabs(a) < std::fabs(b) ? a : b;
    return (b - a) <= 4 * DBL_EPSILON * std::fabs(x) + tol;
  }
};

} // namespace

extern "C" SEXP boost_toms748(SEXP f, SEXP env, SEXP a, SEXP b, SEXP fa,
                              SEXP fb, SEXP tol) {
  RFunction fn;
  fn.call = PROTECT(Rf_lang2(f, R_NilValue));
  fn.env = env;
  WidthTol stop;
  stop.tol = Rf_asReal(tol);
  std::uintmax_t max_iter = 1000;
  n_eval = 0;
  std::pair<double, double> r = boost::math::tools::toms748_solve(
      fn, Rf_asReal(a), Rf_asReal(b), Rf_asReal(fa), Rf_asReal(fb), stop,
      max_iter);
  SEXP out = PROTECT(Rf_allocVector(REALSXP, 3));
  REAL(out)[0] = r.first;
  REAL(out)[1] = r.second;
  REAL(out)[2] = n_eval;
  UNPROTECT(2);
  return out;
}
