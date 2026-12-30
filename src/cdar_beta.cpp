
#include <Rcpp.h>
#include <algorithm>
#include <vector>
#include <cmath>
#include <functional>

using namespace Rcpp;

// [[Rcpp::export]]
double cdar_beta_cpp(
    NumericVector asset_loss,
    NumericVector market_loss,
    double alpha,
    bool fractional
) {
  
  int n = market_loss.size();
  
  if (n == 0) {
    return NA_REAL;
  }
  
  // alpha = 0: all observations receive weight 1
  if (alpha == 0.0) {
    
    double numerator = 0.0;
    double denominator = 0.0;
    
    for (int i = 0; i < n; ++i) {
      numerator += asset_loss[i];
      denominator += market_loss[i];
    }
    
    if (denominator == 0.0) {
      return NA_REAL;
    }
    
    return numerator / denominator;
  }
  
  // Find maximum market drawdown
  if (alpha == 1.0) {
    
    double max_dd = market_loss[0];
    
    for (int i = 1; i < n; ++i) {
      if (market_loss[i] > max_dd) {
        max_dd = market_loss[i];
      }
    }
    
    // Zero maximum drawdown implies zero denominator
    if (max_dd == 0.0) {
      return NA_REAL;
    }
    
    double numerator = 0.0;
    double denominator = 0.0;
    
    for (int i = 0; i < n; ++i) {
      if (market_loss[i] == max_dd) {
        numerator += asset_loss[i];
        denominator += market_loss[i];
      }
    }
    
    if (denominator == 0.0) {
      return NA_REAL;
    }
    
    return numerator / denominator;
  }
  
  // Number of observations in the tail
  double q = (1.0 - alpha) * n;
  int m = static_cast<int>(std::floor(q));
  
  // Floor method
  if (!fractional && m == 0) {
    return NA_REAL;
  }
  
  // Copy market losses for partial selection
  std::vector<double> sorted_dd(
      market_loss.begin(),
      market_loss.end()
  );
  
  double cutoff;
  
  if (fractional) {
    
    if (m == 0) {
      
      cutoff = *std::max_element(
        sorted_dd.begin(),
        sorted_dd.end()
      );
      
    } else {
      
      std::nth_element(
        sorted_dd.begin(),
        sorted_dd.begin() + m,
        sorted_dd.end(),
        std::greater<double>()
      );
      
      cutoff = sorted_dd[m];
    }
    
  } else {
    
    std::nth_element(
      sorted_dd.begin(),
      sorted_dd.begin() + (m - 1),
      sorted_dd.end(),
      std::greater<double>()
    );
    
    cutoff = sorted_dd[m - 1];
  }
  
  // Calculate sums above and at the boundary
  double asset_above = 0.0;
  double market_above = 0.0;
  
  double asset_boundary = 0.0;
  double market_boundary = 0.0;
  
  int n_above = 0;
  int n_boundary = 0;
  
  for (int i = 0; i < n; ++i) {
    
    if (market_loss[i] > cutoff) {
      
      asset_above += asset_loss[i];
      market_above += market_loss[i];
      n_above++;
      
    } else if (market_loss[i] == cutoff) {
      
      asset_boundary += asset_loss[i];
      market_boundary += market_loss[i];
      n_boundary++;
    }
  }
  
  // Boundary weight
  double boundary_weight;
  
  if (fractional) {
    boundary_weight = (q - n_above) / n_boundary;
  } else {
    boundary_weight =
      static_cast<double>(m - n_above) / n_boundary;
  }
  
  // Weighted numerator and denominator
  double numerator =
    asset_above + boundary_weight * asset_boundary;
  
  double denominator =
    market_above + boundary_weight * market_boundary;
  
  if (denominator == 0.0) {
    return NA_REAL;
  }
  
  return numerator / denominator;
}
