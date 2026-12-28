library(xts)
library(zoo)
library(dplyr)
library(PerformanceAnalytics)
library(writexl)


setwd("C:/Users/user/Documents/github/low_beta_euro/dane")

#czyszczenie pamieci
rm(list = ls())
gc()

load(file="dane_euro.RData")

# Załadowanie lokalnego pakietu DrawdownRisk
devtools::load_all(
  "C:/Users/user/Documents/github/DrawdownRisk"
)


# Okres analizy
prices <- dane["2007-10-01/2009-02-28"]

# Ostatnie notowania w miesiącu
monthly_prices <- period.apply(
  prices,
  endpoints(prices, on = "months"),
  function(x) {
    apply(x, 2, function(z) {
      z <- z[!is.na(z)]
      
      if (length(z) == 0) {
        return(NA_real_)
      }
      
      tail(z, 1)
    })
  }
)

# Miesięczne stopy zwrotu
monthly_returns <- monthly_prices / lag(monthly_prices, 1) - 1

# Okres od listopada 2007 do lutego 2009
monthly_returns <- monthly_returns["2007-11/2009-02"]

# Indeks rynkowy – ostatnia kolumna
Rm <- monthly_returns[, ncol(monthly_returns)]

# Stopy zwrotu spółek
R_stocks <- monthly_returns[, -ncol(monthly_returns)]



library(DrawdownRisk)

# Spółki i poziomy alpha
stocks <- c("ETL.PA", "TFFP.PA")
alpha_values <- c(0, 0.5, 0.9, 0.95, 0.99)

# Lista na wyniki
results <- list()

for (stock in stocks) {
  
  # Sprawdzenie dostępności spółki
  if (!stock %in% colnames(R_stocks)) {
    stop(paste("Brak spółki w danych:", stock))
  }
  
  # Połączenie stóp zwrotu spółki i indeksu rynkowego
  data_stock <- na.omit(
    merge(R_stocks[, stock], Rm)
  )
  
  Ri <- data_stock[, 1]
  Rm_stock <- data_stock[, 2]
  
  # ERoD Beta
  beta_erod <- erod_beta(
    Ri,
    Rm_stock,
    epsilon = 1e-6,
    include_initial = TRUE
  )
  
  # CDaR Beta dla różnych poziomów alpha
  beta_cdar <- sapply(alpha_values, function(a) {
    
    cdar_beta(
      Ri,
      Rm_stock,
      alpha = a,
      compounded = FALSE,
      include_initial = TRUE,
      tail_method = "fractional"
    )
    
  })
  
  # Zapis wyników
  results[[stock]] <- data.frame(
    Stock = stock,
    Observations = NROW(Ri),
    ERoD_Beta = beta_erod,
    CDaR_0 = beta_cdar[1],
    CDaR_05 = beta_cdar[2],
    CDaR_09 = beta_cdar[3],
    CDaR_095 = beta_cdar[4],
    CDaR_099 = beta_cdar[5]
  )
}

# Połączenie wyników
results_table <- do.call(rbind, results)

# Wyświetlenie wyników
print(results_table, digits = 5)

# Eksport do Excela
write_xlsx(
  results_table,
  "Drawdown_Beta_ETL_TFFP.xlsx"
)

