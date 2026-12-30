
#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector drawdown_cpp(
    NumericVector r,
    bool compounded = false,
    bool include_initial = true
) {
  
  int n = r.size();
  
  NumericVector dd(n);
  
  double wealth = 0.0;
  double running_max = 0.0;
  
  for (int i = 0; i < n; ++i) {
    
    // Calculate cumulative returns
    if (compounded) {
      wealth = (1.0 + wealth) * (1.0 + r[i]) - 1.0;
    } else {
      wealth += r[i];
    }
    
    // Update running maximum
    if (i == 0 && !include_initial) {
      running_max = wealth;
    } else if (wealth > running_max) {
      running_max = wealth;
    }
    
    // Calculate drawdown
    dd[i] = running_max - wealth;
  }
  
  return dd;
}
