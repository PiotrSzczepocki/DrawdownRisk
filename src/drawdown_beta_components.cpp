
#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
List drawdown_beta_components_cpp(
    NumericVector r,
    NumericVector rm,
    bool compounded = false,
    bool include_initial = true
) {
  
  int n = r.size();
  
  NumericVector asset_loss(n);
  NumericVector market_loss(n);
  IntegerVector peak_index(n);
  
  double asset_wealth = 0.0;
  double market_wealth = 0.0;
  
  double current_peak = 0.0;
  double asset_at_peak = 0.0;
  int current_peak_index = 0;
  
  for (int i = 0; i < n; ++i) {
    
    if (compounded) {
      asset_wealth = (1.0 + asset_wealth) * (1.0 + r[i]) - 1.0;
      market_wealth = (1.0 + market_wealth) * (1.0 + rm[i]) - 1.0;
    } else {
      asset_wealth += r[i];
      market_wealth += rm[i];
    }
    
    int current_index = i + (include_initial ? 1 : 0);
    
    if (i == 0 && !include_initial) {
      current_peak = market_wealth;
      asset_at_peak = asset_wealth;
      current_peak_index = current_index;
    } else if (market_wealth >= current_peak) {
      current_peak = market_wealth;
      asset_at_peak = asset_wealth;
      current_peak_index = current_index;
    }
    
    asset_loss[i] = asset_at_peak - asset_wealth;
    market_loss[i] = current_peak - market_wealth;
    
    // R indexing starts at 1.
    peak_index[i] = current_peak_index + 1;
  }
  
  return List::create(
    Named("asset_loss") = asset_loss,
    Named("market_loss") = market_loss,
    Named("peak_index") = peak_index
  );
}
