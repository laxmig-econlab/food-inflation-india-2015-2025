getwd()
list.files(all.files = TRUE)
load("Food_Inflation_Workspace.RData")
Is()
loadhistory("Food_Inflation_History.Rhistory")
file.show("Food_Inflation_History.Rhistory")

var_data <- data.frame(
  Date = clean_data$Date,
  D_Headline = c(NA, diff(clean_data$Headline_YoY)),
  D_Food = c(NA, diff(clean_data$Food_YoY))
)
colSums(is.na(var_data))
head(var_data)
var_lag_selection <- function(dat, max_lag = 6) {
  
  Y_all <- as.matrix(dat[, c("D_Headline", "D_Food")])
  dates <- as.Date(dat$Date)
  
  n <- nrow(dat)
  k <- ncol(Y_all)
  
  results <- data.frame(
    Lag = 1:max_lag,
    AIC = NA_real_,
    BIC = NA_real_
  )
  
  for (p in 1:max_lag) {
    
    valid_rows <- sapply((p + 1):n, function(t) {
      
      idx <- (t - p):t
      
      consecutive <- all(
        as.numeric(diff(dates[idx])) >= 28 &
          as.numeric(diff(dates[idx])) <= 31
      )
      
      consecutive && all(complete.cases(Y_all[idx, ]))
    })
    
    rows <- (p + 1):n
    rows <- rows[valid_rows]
    
    Y <- Y_all[rows, , drop = FALSE]
    
    X <- matrix(1, nrow = length(rows), ncol = 1)
    
    for (j in 1:p) {
      X <- cbind(
        X,
        Y_all[rows - j, , drop = FALSE]
      )
    }
    
    B <- solve(crossprod(X), crossprod(X, Y))
    E <- Y - X %*% B
    
    Sigma <- crossprod(E) / nrow(E)
    
    logdet <- as.numeric(
      determinant(Sigma, logarithm = TRUE)$modulus
    )
    
    parameters <- k * (1 + k * p)
    obs <- nrow(Y)
    
    results$AIC[p] <- logdet +
      2 * parameters / obs
    
    results$BIC[p] <- logdet +
      log(obs) * parameters / obs
  }
  
  results
}
lag_results <- var_lag_selection(var_data, 6)
print(lag_results)
cat("AIC preferred lag:",
    lag_results$Lag[which.min(lag_results$AIC)], "\n")
cat("BIC preferred lag:",
    lag_results$Lag[which.min(lag_results$BIC)], "\n")

var_data <- data.frame(
  Date = clean_data$Date,
  D_Headline = c(NA, diff(clean_data$Headline_YoY)),
  D_Food = c(NA, diff(clean_data$Food_YoY))
)
Y <- as.matrix(var_data[, c("D_Headline", "D_Food")])
dates <- as.Date(var_data$Date)
valid_rows <- (3:nrow(var_data))[
  sapply(3:nrow(var_data), function(t) {
    
    idx <- (t - 2):t
    
    consecutive <- all(
      as.numeric(diff(dates[idx])) >= 28 &
        as.numeric(diff(dates[idx])) <= 31
    )
    
    consecutive && all(complete.cases(Y[idx, ]))
  })
]
var_model_data <- data.frame(
  H = Y[valid_rows, 1],
  F = Y[valid_rows, 2],
  H_lag1 = Y[valid_rows - 1, 1],
  F_lag1 = Y[valid_rows - 1, 2],
  H_lag2 = Y[valid_rows - 2, 1],
  F_lag2 = Y[valid_rows - 2, 2]
)
print(dim(var_model_data))
print(head(var_model_data))

var_headline <- lm(
  H ~ H_lag1 + F_lag1 + H_lag2 + F_lag2,
  data = var_model_data
)
ar_food <- lm(
  F ~ H_lag1 + F_lag1 + H_lag2 + F_lag2,
  data = var_model_data
)
summary(var_headline)
summary(ar_food)

restricted_H <- lm(
  H ~ H_lag1 + H_lag2,
  data = var_model_data
)
granger_food_headline <- anova(
  restricted_H,
  var_headline
)

print(granger_food_headline)

restricted_F <- lm(
  F ~ F_lag1 + F_lag2,
  data = var_model_data
)

granger_headline_food <- anova(
  restricted_F,
  ar_food
)
print(granger_headline_food)

Box.test(
  residuals(var_headline),
  lag = 12,
  type = "Ljung-Box"
)
Box.test(
  residuals(ar_food),
  lag = 12,
  type = "Ljung-Box"
)
lmtest::bgtest(var_headline, order = 12)
lmtest::bgtest(ar_food, order = 12)
lmtest::bptest(var_headline)

A1 <- rbind(
  c(coef(var_headline)["H_lag1"],
    coef(var_headline)["F_lag1"]),
  c(coef(ar_food)["H_lag1"],
    coef(ar_food)["F_lag1"])
)
A2 <- rbind(
  c(coef(var_headline)["H_lag2"],
    coef(var_headline)["F_lag2"]),
  c(coef(ar_food)["H_lag2"],
    coef(ar_food)["F_lag2"])
)

resid_matrix <- cbind(
  residuals(var_headline),
  residuals(ar_food)
)
Sigma <- cov(resid_matrix)
horizon <- 12
Phi <- array(0, dim = c(2, 2, horizon + 1))
Phi[, , 1] <- diag(2)
Phi[, , 2] <- A1

for (h in 2:horizon) {
  Phi[, , h + 1] <-
    A1 %*% Phi[, , h] +
    A2 %*% Phi[, , h - 1]
}
GIRF <- array(0, dim = c(2, 2, horizon + 1))
for (h in 0:horizon) {
  for (j in 1:2) {
    GIRF[, j, h + 1] <-
      Phi[, , h + 1] %*% Sigma[, j] /
      sqrt(Sigma[j, j])
  }
}
print(round(GIRF, 4))

par(mfrow = c(2, 2))
plot(0:horizon, GIRF[1, 1, ],
     type = "b", main = "Headline response to Headline shock",
     xlab = "Months", ylab = "Response")
plot(0:horizon, GIRF[1, 2, ],
     type = "b", main = "Headline response to Food shock",
     xlab = "Months", ylab = "Response")
plot(0:horizon, GIRF[2, 1, ],
     type = "b", main = "Food response to Headline shock",
     xlab = "Months", ylab = "Response")
plot(0:horizon, GIRF[2, 2, ],
     type = "b", main = "Food response to Food shock",
     xlab = "Months", ylab = "Response")
par(mfrow = c(1, 1))
A1
A2

A1 <- matrix(c(
  -0.4794813, -1.2726157,
  0.3340842,  0.8393699
), nrow = 2)
A2 <- matrix(c(
  -0.3655026, -1.2678982,
  -0.002379718, 0.212027131
), nrow = 2)
companion <- rbind(
  cbind(A1, A2),
  cbind(diag(2), matrix(0, 2, 2))
)
eigenvalues <- eigen(companion)$values
print(eigenvalues)
print(Mod(eigenvalues))
if (all(Mod(eigenvalues) < 1)) {
  print("VAR model is stable")
} else {
  print("VAR model is unstable")
}
names(var_data)
head(var_data)
apply(resid_matrix, 2, var)
vol_data <- clean_data
vol_data$Date <- as.Date(vol_data$Date)
vol_data$Period <- ifelse(
  vol_data$Date < as.Date("2020-03-01"),
  "Pre-COVID",
  ifelse(
    vol_data$Date <= as.Date("2021-12-01"),
    "COVID",
    "Post-COVID"
  )
)
table(vol_data$Period)
vol_summary <- do.call(rbind, lapply(
  split(vol_data, vol_data$Period),
  function(d) {
    data.frame(
      Period = unique(d$Period),
      Variable = c("Headline Inflation", "Food Inflation"),
      Observations = c(
        sum(!is.na(d$Headline_YoY)),
        sum(!is.na(d$Food_YoY))
      ),
      Mean = c(
        mean(d$Headline_YoY, na.rm = TRUE),
        mean(d$Food_YoY, na.rm = TRUE)
      ),
      SD = c(
        sd(d$Headline_YoY, na.rm = TRUE),
        sd(d$Food_YoY, na.rm = TRUE)
      ),
      Variance = c(
        var(d$Headline_YoY, na.rm = TRUE),
        var(d$Food_YoY, na.rm = TRUE)
      ),
      IQR = c(
        IQR(d$Headline_YoY, na.rm = TRUE),
        IQR(d$Food_YoY, na.rm = TRUE)
      )
    )
  }
))
print(vol_summary, row.names = FALSE)

break_data <- vol_data[
  complete.cases(
    vol_data$Headline_YoY,
    vol_data$Food_YoY,
    vol_data$Period
  ), 
]
break_data$Period <- factor(
  break_data$Period,
  levels = c("Pre-COVID", "COVID", "Post-COVID")
)
break_model <- lm(
  Headline_YoY ~ Food_YoY * Period,
  data = break_data
)
break_vcov <- sandwich::NeweyWest(
  break_model,
  lag = 12,
  prewhite = FALSE,
  adjust = TRUE
)
lmtest::coeftest(
  break_model,
  vcov. = break_vcov
)
break_data <- break_data[order(break_data$Date), ]
break_model <- lm(
  Headline_YoY ~ Food_YoY * Period,
  data = break_data
)
hac_base <- function(model, lag = 12) {
  
  X <- model.matrix(model)
  u <- residuals(model)
  
  n <- nrow(X)
  k <- ncol(X)
  
  Z <- X * as.numeric(u)
  
  meat <- crossprod(Z)
  
  for (j in 1:lag) {
    
    weight <- 1 - j / (lag + 1)
    
    Gamma <- crossprod(
      Z[(j + 1):n, , drop = FALSE],
      Z[1:(n - j), , drop = FALSE]
    )
    
    meat <- meat + weight * (Gamma + t(Gamma))
  }
  
  bread <- solve(crossprod(X))
  
  V <- bread %*% meat %*% bread
  
  V <- V * n / (n - k)
  
  return(V)
}
break_vcov <- hac_base(break_model, lag = 12)
break_se <- sqrt(diag(break_vcov))
break_results <- data.frame(
  Estimate = coef(break_model),
  HAC_SE = break_se,
  t_value = coef(break_model) / break_se,
  p_value = 2 * pt(
    abs(coef(break_model) / break_se),
    df = df.residual(break_model),
    lower.tail = FALSE
  )
)
print(round(break_results, 4))
names(vol_data)
fligner.test(Headline_YoY ~ Period, data = vol_data)
fligner.test(Food_YoY ~ Period, data = vol_data)
savehistory("Food_Inflation_History.Rhistory")
save.image("Food_Inflation_Workspace.RData")
