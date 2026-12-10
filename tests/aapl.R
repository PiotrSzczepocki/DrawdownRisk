library(quantmod)
library(xts)

# Zakres danych: ostatnie 10 lat

date_from <- as.Date("2016-09-01")
date_to   <- as.Date("2026-09-01")

# Apple
AAPL <- getSymbols(
  "AAPL",
  src = "yahoo",
  from = date_from,
  to = date_to,
  auto.assign = FALSE
)

# S&P 500
SP500 <- getSymbols(
  "^GSPC",
  src = "yahoo",
  from = date_from,
  to = date_to,
  auto.assign = FALSE
)


head(AAPL)
tail(AAPL)

head(SP500)
tail(SP500)

dim(AAPL)
dim(SP500)

first(index(AAPL))
last(index(AAPL))

first(index(SP500))
last(index(SP500))

first(index(AAPL))
last(index(AAPL))



# Pobranie cen skorygowanych
P_AAPL <- Ad(AAPL)
P_SP500 <- Ad(SP500)

# Połączenie szeregów i usunięcie brakujących obserwacji
prices <- na.omit(merge(P_AAPL, P_SP500))

colnames(prices) <- c("AAPL", "SP500")

# Dzienne logarytmiczne stopy zwrotu
returns <- diff(log(prices))
returns <- na.omit(returns)

# Kontrola
dim(returns)
head(returns)
tail(returns)

# Proste dzienne stopy zwrotu
returns_simple <- diff(prices) / lag(prices, 1)

returns_simple <- na.omit(returns_simple)

# Kontrola
dim(returns_simple)
head(returns_simple)



# ERoD Beta
beta_erod_aapl <- erod_beta(
  r = returns_simple$AAPL,
  rm = returns_simple$SP500,
  epsilon = 1e-6,
  compounded = FALSE
)

# CDaR Beta
beta_cdar_aapl <- cdar_beta(
  r = returns_simple$AAPL,
  rm = returns_simple$SP500,
  alpha = 0.9,
  compounded = FALSE
)

beta_erod_aapl
beta_cdar_aapl



# MaxDD - wariant compounded
maxdd_aapl_comp <- max_drawdown(
  returns_simple$AAPL,
  compounded = TRUE
)

# MaxDD - wariant uncompounded
maxdd_aapl_uncomp <- max_drawdown(
  returns_simple$AAPL,
  compounded = FALSE
)

maxdd_aapl_comp
maxdd_aapl_uncomp

# Wealth index AAPL
wealth_aapl <- cumprod(1 + returns_simple$AAPL)

# Dodajemy kapitał początkowy równy 1
wealth_aapl <- c(1, as.numeric(wealth_aapl))

# Procentowy drawdown
dd_pct <- 1 - wealth_aapl / cummax(wealth_aapl)

# Maximum Drawdown
maxdd_pct <- max(dd_pct)

maxdd_pct

max_drawdown_pct(returns_simple$AAPL)








# Miesięczne ceny - ostatnia sesja miesiąca
prices_monthly <- to.monthly(
  prices,
  indexAt = "lastof",
  OHLC = FALSE
)

# Miesięczne proste stopy zwrotu
returns_monthly <- na.omit(
  diff(prices_monthly) / lag(prices_monthly, 1)
)

# Klasyczna beta
beta_standard_monthly <- cov(
  returns_monthly$AAPL,
  returns_monthly$SP500
) / var(returns_monthly$SP500)

beta_standard_monthly

dim(returns_monthly)
head(returns_monthly)