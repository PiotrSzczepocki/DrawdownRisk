# Dane teoretyczne
r1 <- c(rep(-0.06, 10), rep(0.06, 10))
rm1 <- c(rep(-0.02, 10), rep(-0.04, 10))

r2 <- rep(c(-0.06, 0.06), 10)
rm2 <- rep(c(-0.02, -0.04), 10)

securities <- list(
  "Security 1" = list(r = r1, rm = rm1),
  "Security 2" = list(r = r2, rm = rm2)
)

# Standard Beta
standard_results_theoretical <- data.frame(
  Security = names(securities),
  Standard_Beta = sapply(securities, function(x) {
    standard_beta(x$r, x$rm)
  })
)

# ERoD Beta
erod_results_theoretical <- data.frame(
  Security = names(securities),
  ERoD_no_w0 = sapply(securities, function(x) {
    erod_beta(x$r, x$rm, epsilon = 1e-8)
  }),
  ERoD_w0 = sapply(securities, function(x) {
    erod_beta_w0(x$r, x$rm, epsilon = 1e-8)
  })
)

# CDaR Beta
alphas <- c(0.01, 0.05, 0.10, 0.5, 0.9, 0.95, 0.99)

cdar_results_theoretical <- do.call(rbind, lapply(
  names(securities),
  function(security) {
    
    x <- securities[[security]]
    
    no_w0 <- sapply(alphas, function(a) {
      cdar_beta(x$r, x$rm, alpha = a)
    })
    
    with_w0 <- sapply(alphas, function(a) {
      cdar_beta_w0(x$r, x$rm, alpha = a)
    })
    
    data.frame(
      Security = c(security, security),
      Variant = c("Without w0", "With w0"),
      rbind(no_w0, with_w0),
      check.names = FALSE
    )
  }
))

colnames(cdar_results_theoretical) <- c(
  "Security", "Variant", as.character(alphas)
)

# Zaokrąglenie
cdar_results_theoretical[-c(1, 2)] <-
  round(cdar_results_theoretical[-c(1, 2)], 3)

cdar_results_theoretical

 

# Zaokrąglenie wyników
standard_results_theoretical[-1] <-
  round(standard_results_theoretical[-1], 3)

erod_results_theoretical[-1] <-
  round(erod_results_theoretical[-1], 3)

cdar_results_theoretical[-c(1, 2)] <-
  round(cdar_results_theoretical[-c(1, 2)], 3)

standard_results_theoretical
erod_results_theoretical
cdar_results_theoretical


library(openxlsx)

# Tworzenie skoroszytu
wb_theoretical <- createWorkbook()

# Dodanie arkuszy
addWorksheet(wb_theoretical, "Standard_Beta")
addWorksheet(wb_theoretical, "ERoD")
addWorksheet(wb_theoretical, "CDaR")

# Zapis danych
writeData(
  wb_theoretical,
  "Standard_Beta",
  standard_results_theoretical
)

writeData(
  wb_theoretical,
  "ERoD",
  erod_results_theoretical
)

writeData(
  wb_theoretical,
  "CDaR",
  cdar_results_theoretical
)

# Formatowanie nagłówków
header_style <- createStyle(
  textDecoration = "bold",
  fgFill = "#D9EAF7",
  border = "Bottom"
)

# Formatowanie liczb
number_style <- createStyle(
  numFmt = "0.000"
)

for (sheet in names(wb_theoretical)) {
  
  addStyle(
    wb_theoretical,
    sheet,
    style = header_style,
    rows = 1,
    cols = 1:10,
    gridExpand = TRUE
  )
  
  setColWidths(
    wb_theoretical,
    sheet,
    cols = 1:10,
    widths = "auto"
  )
}

# Standard Beta
addStyle(
  wb_theoretical,
  "Standard_Beta",
  style = number_style,
  rows = 2:3,
  cols = 2,
  gridExpand = TRUE
)

# ERoD Beta
addStyle(
  wb_theoretical,
  "ERoD",
  style = number_style,
  rows = 2:3,
  cols = 2:3,
  gridExpand = TRUE
)

# CDaR Beta
addStyle(
  wb_theoretical,
  "CDaR",
  style = number_style,
  rows = 2:5,
  cols = 3:9,
  gridExpand = TRUE
)

# Zamrożenie pierwszego wiersza
for (sheet in names(wb_theoretical)) {
  freezePane(wb_theoretical, sheet, firstRow = TRUE)
}

# Zapis pliku
saveWorkbook(
  wb_theoretical,
  "Theoretical_Drawdown_Beta_Comparison.xlsx",
  overwrite = TRUE
)

####################################################################3


# Porównanie metod CDaR Beta – przykład teoretyczny

alphas <- c(0.01, 0.05, 0.10, 0.5, 0.9, 0.95, 0.99)

cdar_theoretical_comparison <- do.call(rbind, lapply(
  list(
    "Security 1" = list(r = r1, rm = rm1),
    "Security 2" = list(r = r2, rm = rm2)
  ),
  function(x) {
    
    data.frame(
      Alpha = alphas,
      Fractional = sapply(alphas, function(a) {
        cdar_beta(x$r, x$rm, alpha = a)
      }),
      Floor = sapply(alphas, function(a) {
        cdar_beta_floor(x$r, x$rm, alpha = a)
      })
    )
  }
))

rownames(cdar_theoretical_comparison) <- NULL




cdar_theoretical_comparison <- do.call(rbind, lapply(
  c("Security 1", "Security 2"),
  function(security) {
    
    x <- securities[[security]]
    
    data.frame(
      Security = security,
      Alpha = alphas,
      Fractional = sapply(alphas, function(a) {
        cdar_beta(x$r, x$rm, alpha = a)
      }),
      Floor = sapply(alphas, function(a) {
        cdar_beta_floor(x$r, x$rm, alpha = a)
      })
    )
  }
))

cdar_theoretical_comparison[-c(1, 2)] <-
  round(cdar_theoretical_comparison[-c(1, 2)], 3)

cdar_theoretical_comparison


# Skumulowane stopy zwrotu
w <- cumsum(r1)
wm <- cumsum(rm1)

T <- length(r1)

dd_market <- numeric(T)
losses_asset <- numeric(T)

for (t in 1:T) {
  s <- which.max(wm[1:t])
  
  dd_market[t] <- wm[s] - wm[t]
  losses_asset[t] <- w[s] - w[t]
}

# Zestawienie obserwacji
diagnostics <- data.frame(
  t = 1:T,
  Market_DD = dd_market,
  Asset_Loss = losses_asset
)

# Dwie największe obserwacje
diagnostics <- diagnostics[
  order(diagnostics$Market_DD, decreasing = TRUE),
]

head(diagnostics, 5)


m <- floor((1 - 0.9) * length(r1))

m

ord <- order(dd_market, decreasing = TRUE)

sum(losses_asset[ord[1:m]]) /
  sum(dd_market[ord[1:m]])