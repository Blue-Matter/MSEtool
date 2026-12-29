#include <Rcpp.h>

// [[Rcpp::init]]
void ForceSymbols(DllInfo *dll) {
  R_forceSymbols(dll, TRUE);
}
