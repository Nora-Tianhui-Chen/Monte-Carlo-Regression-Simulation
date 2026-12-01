set.seed(302)

n_obs <- 100         
n <- 1000             

slope_estimate <- numeric(n)
p_value <- numeric(n)

run_sim <- function() {
  
  
  x <- rnorm(n_obs, mean = 5, sd = 2)
  epsilon <- rnorm(n_obs, mean = 0, sd = 1)
  y <- 2 + 3*x + epsilon
  
  
  model <- lm(y ~ x)
  
  coefficient_table <- summary(model)$coefficients
  
  
  c(
    slope = coefficient_table["x", "Estimate"],
    p_value = coefficient_table["x", "Pr(>|t|)"]
  )
}

for (i in 1:n) {
  
  result <- run_sim()
  
  slope_estimate[i] <- result["slope"]
  p_value[i] <- result["p_value"]
}

head(slope_estimate, 10)
head(p_value, 10)

mean(p_value)

hist(slope_estimate,
     breaks = 30,
     main = "Sampling Distribution of Slope Estimates",
     xlab = expression(hat(beta)[1]),
     col = "lightblue",
     border = "white")

t_stat <- numeric(n)
F_stat <- numeric(n)

run_sim <- function(){
  
  x <- rnorm(n_obs, mean = 5, sd = 2)
  epsilon <- rnorm(n_obs, mean = 0, sd = 1)
  y <- 2 + 3*x + epsilon
  
  model <- lm(y ~ x)
  
  summary_model <- summary(model)
  
  t_value <- unname(summary_model$coefficients["x","t value"])
  
  F_value <- unname(summary_model$fstatistic[1])
  
  c(t = t_value,
    F = F_value)
}

for(i in 1:n){
  
  result <- run_sim()
  
  t_stat[i] <- result["t"]
  
  F_stat[i] <- result["F"]
  
}
plot(t_stat,
     F_stat,
     xlab = "t statistic",
     ylab = "F statistic",
     main = "F-statistic vs t-statistic",
     pch = 16,
     col = "steelblue")

t_stat <- numeric(n)
F_stat <- numeric(n)

run_sim <- function(){
  
  x1 <- rnorm(n_obs, mean = 5, sd = 2)
  x2 <- rnorm(n_obs, mean = 3, sd = 1)
  epsilon <- rnorm(n_obs, mean = 0, sd = 1)
 
  y <- 2 + 3*x1 + 2*x2 + epsilon
  
  model <- lm(y ~ x1 + x2)
  
  summary_model <- summary(model)
  
  t_value <- unname(summary_model$coefficients["x1","t value"])
  F_value <- unname(summary_model$fstatistic[1])
  
  c(t = t_value,
    F = F_value)
}

for(i in 1:n){
  
  result <- run_sim()
  
  t_stat[i] <- result["t"]
  F_stat[i] <- result["F"]
}

plot(t_stat,
     F_stat,
     xlab = "t statistic for beta1",
     ylab = "Global F statistic",
     main = "MLR: F-statistic vs t-statistic",
     pch = 16,
     col = "steelblue")
