library(quantmod)
library(xts)

# Symbole
tickers <- c("NI", "GILD", "PPG", "QCOM", "^GSPC")

# Pobranie danych dziennych
data_daily <- lapply(tickers, function(ticker) {
  getSymbols(
    ticker,
    src = "yahoo",
    from = "2007-10-01",
    to = "2009-03-01",
    auto.assign = FALSE
  )
})

names(data_daily) <- c("NI", "GILD", "PPG", "QCOM", "SP500")

prices_daily <- merge(
  Ad(data_daily$NI),
  Ad(data_daily$GILD),
  Ad(data_daily$PPG),
  Ad(data_daily$QCOM),
  Cl(data_daily$SP500)
)

colnames(prices_daily) <- c(
  "NI", "GILD", "PPG", "QCOM", "SP500"
)

head(prices_daily)
tail(prices_daily)

# Ostatnia dostępna cena w każdym miesiącu
prices_monthly <- apply.monthly(prices_daily, last)

# Miesięczne proste stopy zwrotu
returns_monthly <- ROC(
  prices_monthly,
  n = 1,
  type = "discrete"
)

# Okres: listopad 2007 - luty 2009
returns_monthly <- returns_monthly["2007-11/2009-02"]

# Kontrola
dim(returns_monthly)
returns_monthly

# Para NI - GILD
returns_NI_GILD <- returns_monthly[, c("NI", "GILD", "SP500")]

# Para PPG - QCOM
returns_PPG_QCOM <- returns_monthly[, c("PPG", "QCOM", "SP500")]



# Suma miesięcznych stóp zwrotu (arytmetyczna)
sum_returns <- colSums(returns_monthly)

# Skumulowana stopa zwrotu (geometryczna)
compounded_returns <- apply(
  1 + returns_monthly,
  2,
  prod
) - 1

round(rbind(
  Sum = sum_returns,
  Compounded = compounded_returns
) * 100, 2)



# NI i GILD
beta_standard_1 <- c(
  NI = standard_beta(
    returns_monthly$NI,
    returns_monthly$SP500
  ),
  GILD = standard_beta(
    returns_monthly$GILD,
    returns_monthly$SP500
  )
)

# PPG i QCOM
beta_standard_2 <- c(
  PPG = standard_beta(
    returns_monthly$PPG,
    returns_monthly$SP500
  ),
  QCOM = standard_beta(
    returns_monthly$QCOM,
    returns_monthly$SP500
  )
)

round(c(beta_standard_1, beta_standard_2), 3)


# NI i GILD
beta_erod_1 <- c(
  NI = erod_beta(
    returns_monthly$NI,
    returns_monthly$SP500,
    epsilon = 1e-8
  ),
  GILD = erod_beta(
    returns_monthly$GILD,
    returns_monthly$SP500,
    epsilon = 1e-8
  )
)

# PPG i QCOM
beta_erod_2 <- c(
  PPG = erod_beta(
    returns_monthly$PPG,
    returns_monthly$SP500,
    epsilon = 1e-8
  ),
  QCOM = erod_beta(
    returns_monthly$QCOM,
    returns_monthly$SP500,
    epsilon = 1e-8
  )
)

round(c(beta_erod_1, beta_erod_2), 3)



erod_beta_w0 <- function(r, rm, epsilon = 1e-8) {
  
  # Arytmetyczne skumulowane stopy zwrotu
  w <- c(0, cumsum(as.numeric(r)))
  wm <- c(0, cumsum(as.numeric(rm)))
  
  T <- length(r)
  
  numerator <- 0
  denominator <- 0
  
  for (t in 1:T) {
    
    # Indeks szczytu rynku, z uwzględnieniem chwili 0
    s <- which.max(wm[1:(t + 1)])
    
    # Drawdown rynku
    dd_market <- wm[s] - wm[t + 1]
    
    if (dd_market >= epsilon) {
      
      # Strata spółki względem szczytu rynku
      numerator <- numerator + w[s] - w[t + 1]
      
      # Drawdown rynku
      denominator <- denominator + dd_market
    }
  }
  
  return(numerator / denominator)
}


beta_erod_w0 <- c(
  NI = erod_beta_w0(
    returns_monthly$NI, returns_monthly$SP500
  ),
  GILD = erod_beta_w0(
    returns_monthly$GILD, returns_monthly$SP500
  ),
  PPG = erod_beta_w0(
    returns_monthly$PPG, returns_monthly$SP500
  ),
  QCOM = erod_beta_w0(
    returns_monthly$QCOM, returns_monthly$SP500
  )
)

cdar_beta_w0 <- function(r, rm, alpha = 0.01) {
  
  w <- c(0, cumsum(as.numeric(r)))
  wm <- c(0, cumsum(as.numeric(rm)))
  
  T <- length(r)
  
  dd_market <- numeric(T)
  losses_asset <- numeric(T)
  
  for (t in 1:T) {
    
    s <- which.max(wm[1:(t + 1)])
    
    dd_market[t] <- wm[s] - wm[t + 1]
    losses_asset[t] <- w[s] - w[t + 1]
  }
  
  # Liczba obserwacji w ogonie
  q <- (1 - alpha) * T
  
  # Wagi dla największych drawdownów rynku
  ord <- order(dd_market, decreasing = TRUE)
  
  weights <- numeric(T)
  m <- floor(q)
  delta <- q - m
  
  if (m > 0) {
    weights[ord[1:m]] <- 1
  }
  
  if (delta > 0 && m < T) {
    weights[ord[m + 1]] <- delta
  }
  
  # Beta CDaR
  sum(weights * losses_asset) /
    sum(weights * dd_market)
}

round(beta_erod_w0, 3)


beta_cdar_w0 <- c(
  NI = cdar_beta_w0(
    returns_monthly$NI, returns_monthly$SP500, alpha = 0.01
  ),
  GILD = cdar_beta_w0(
    returns_monthly$GILD, returns_monthly$SP500, alpha = 0.01
  ),
  PPG = cdar_beta_w0(
    returns_monthly$PPG, returns_monthly$SP500, alpha = 0.01
  ),
  QCOM = cdar_beta_w0(
    returns_monthly$QCOM, returns_monthly$SP500, alpha = 0.01
  )
)

round(beta_cdar_w0, 3)




alphas <- c(0.01, 0.05, 0.10, 0.5, 0.9, 0.95, 0.99)

beta_cdar_comparison <- sapply(alphas, function(a) {
  c(
    NI = cdar_beta_w0(returns_monthly$NI, returns_monthly$SP500, alpha = a),
    GILD = cdar_beta_w0(returns_monthly$GILD, returns_monthly$SP500, alpha = a),
    PPG = cdar_beta_w0(returns_monthly$PPG, returns_monthly$SP500, alpha = a),
    QCOM = cdar_beta_w0(returns_monthly$QCOM, returns_monthly$SP500, alpha = a)
  )
})

colnames(beta_cdar_comparison)=c("0.01", "0.05", "0.10","0.5", "0.9", "0.95", "0.99")
round(beta_cdar_comparison, 3)


beta_erod <- c(
  NI = erod_beta(
    returns_monthly$NI, returns_monthly$SP500,
    epsilon = 1e-8
  ),
  GILD = erod_beta(
    returns_monthly$GILD, returns_monthly$SP500,
    epsilon = 1e-8
  ),
  PPG = erod_beta(
    returns_monthly$PPG, returns_monthly$SP500,
    epsilon = 1e-8
  ),
  QCOM = erod_beta(
    returns_monthly$QCOM, returns_monthly$SP500,
    epsilon = 1e-8
  )
)

round(beta_erod, 3)


beta_cdar_comparison_no_w0 <- sapply(alphas, function(a) {
  c(
    NI = cdar_beta(
      returns_monthly$NI, returns_monthly$SP500, alpha = a
    ),
    GILD = cdar_beta(
      returns_monthly$GILD, returns_monthly$SP500, alpha = a
    ),
    PPG = cdar_beta(
      returns_monthly$PPG, returns_monthly$SP500, alpha = a
    ),
    QCOM = cdar_beta(
      returns_monthly$QCOM, returns_monthly$SP500, alpha = a
    )
  )
})

colnames(beta_cdar_comparison_no_w0) <- c(
  "0.01", "0.05", "0.10", "0.5", "0.9", "0.95", "0.99"
)

round(beta_cdar_comparison_no_w0, 3)


library(openxlsx)

# 1. Stopy zwrotu
returns_df <- data.frame(
  Date = as.Date(index(returns_monthly)),
  coredata(returns_monthly)
)

# 2. Podsumowanie stóp zwrotu
summary_returns <- data.frame(
  Asset = colnames(returns_monthly),
  Sum = as.numeric(colSums(returns_monthly)),
  Compounded = as.numeric(
    apply(1 + returns_monthly, 2, prod) - 1
  )
)

# 3. Standard Beta i ERoD Beta
beta_standard <- c(
  beta_standard_1,
  beta_standard_2
)

summary_betas <- data.frame(
  Asset = c("NI", "GILD", "PPG", "QCOM"),
  Standard_Beta = as.numeric(beta_standard),
  ERoD_no_w0 = as.numeric(beta_erod),
  ERoD_w0 = as.numeric(beta_erod_w0)
)

# 3. Standard Beta
standard_results <- data.frame(
  Asset = c("NI", "GILD", "PPG", "QCOM"),
  Standard_Beta = as.numeric(beta_standard)
)

# 4. ERoD Beta
erod_results <- data.frame(
  Asset = c("NI", "GILD", "PPG", "QCOM"),
  ERoD_no_w0 = as.numeric(beta_erod),
  ERoD_w0 = as.numeric(beta_erod_w0)
)

# 5. CDaR Beta
cdar_no_w0 <- data.frame(
  Asset = rownames(beta_cdar_comparison_no_w0),
  beta_cdar_comparison_no_w0,
  check.names = FALSE
)

cdar_w0 <- data.frame(
  Asset = rownames(beta_cdar_comparison),
  beta_cdar_comparison,
  check.names = FALSE
)

cdar_results <- rbind(
  cbind(Variant = "Without w0", cdar_no_w0),
  cbind(Variant = "With w0", cdar_w0)
)

# 6. Tworzenie skoroszytu
wb <- createWorkbook()

addWorksheet(wb, "Returns")
addWorksheet(wb, "Summary")
addWorksheet(wb, "Standard_Beta")
addWorksheet(wb, "ERoD")
addWorksheet(wb, "CDaR")

writeData(wb, "Returns", returns_df)
writeData(wb, "Summary", summary_returns)
writeData(wb, "Standard_Beta", standard_results)
writeData(wb, "ERoD", erod_results)
writeData(wb, "CDaR", cdar_results)

# Formatowanie
header_style <- createStyle(
  textDecoration = "bold",
  fgFill = "#D9EAF7",
  border = "Bottom"
)

number_style <- createStyle(numFmt = "0.000")

for (sheet in names(wb)) {
  addStyle(
    wb, sheet,
    style = header_style,
    rows = 1,
    cols = 1:20,
    gridExpand = TRUE
  )
  setColWidths(wb, sheet, cols = 1:20, widths = "auto")
}

addStyle(wb, "Standard_Beta", number_style,
         rows = 2:5, cols = 2, gridExpand = TRUE)

addStyle(wb, "ERoD", number_style,
         rows = 2:5, cols = 2:3, gridExpand = TRUE)

addStyle(wb, "CDaR", number_style,
         rows = 2:9, cols = 3:9, gridExpand = TRUE)

# Zapis
saveWorkbook(
  wb,
  "Drawdown_Beta_Comparison.xlsx",
  overwrite = TRUE
)

 