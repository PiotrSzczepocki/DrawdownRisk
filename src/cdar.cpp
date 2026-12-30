
#include <Rcpp.h>
#include <algorithm>
#include <vector>
#include <cmath>

using namespace Rcpp;

// [[Rcpp::export]]
double cdar_cpp(
    NumericVector r,
    double alpha,
    bool compounded = false,
    bool include_initial = true
) {
  
  R_xlen_t n = r.size();
  
  if (n == 0) {
    return NA_REAL;
  }
  
  // Calculate drawdowns
  std::vector<double> dd(n);
  
  double wealth = 0.0;
  double running_max = 0.0;
  
  double sum_dd = 0.0;
  double max_dd = 0.0;
  
  for (R_xlen_t i = 0; i < n; ++i) {
    
    if (compounded) {
      wealth = (1.0 + wealth) * (1.0 + r[i]) - 1.0;
    } else {
      wealth += r[i];
    }
    
    if (i == 0 && !include_initial) {
      running_max = wealth;
    } else if (wealth > running_max) {
      running_max = wealth;
    }
    
    double d = running_max - wealth;
    
    dd[i] = d;
    sum_dd += d;
    
    if (d > max_dd) {
      max_dd = d;
    }
  }
  
  // Special cases
  if (alpha == 0.0) {
    return sum_dd / n;
  }
  
  if (alpha == 1.0) {
    return max_dd;
  }
  
  // Number of observations in the upper tail
  double q = (1.0 - alpha) * n;
  
  R_xlen_t n_full = static_cast<R_xlen_t>(std::floor(q));
  double fraction = q - n_full;
  
  // Determine the cutoff using partial selection
  double cutoff;
  
  if (fraction > 0.0) {
    
    if (n_full == 0) {
      
      cutoff = *std::max_element(dd.begin(), dd.end());
      
    } else {
      
      std::nth_element(
        dd.begin(),
        dd.begin() + n_full,
        dd.end(),
        std::greater<double>()
      );
      
      cutoff = dd[n_full];
    }
    
  } else {
    
    std::nth_element(
      dd.begin(),
      dd.begin() + (n_full - 1),
      dd.end(),
      std::greater<double>()
    );
    
    cutoff = dd[n_full - 1];
  }
  
  // Sum observations strictly above the cutoff
  double tail_sum = 0.0;
  R_xlen_t n_above = 0;
  
  for (R_xlen_t i = 0; i < n; ++i) {
    
    if (dd[i] > cutoff) {
      tail_sum += dd[i];
      n_above++;
    }
  }
  
  // Include the required fraction of the boundary observation
  tail_sum += (q - n_above) * cutoff;
  
  return tail_sum / q;
}
