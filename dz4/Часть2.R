library(pid)
rm(list = ls())

set.seed(42)

## -------------------------------
## Задание начальной точки
## -------------------------------

start_center <- c(P = 3.37, H = 79)
delta <- c(P = 0.15, H = 8)

coded_P <- c(0, -1,  1, -1,  1)
coded_H <- c(0, -1, -1,  1,  1)

real_P <- start_center["P"] + coded_P * delta["P"]
real_H <- start_center["H"] + coded_H * delta["H"]

response <- numeric(length(real_P))
for (i in seq_along(response)) {
  response[i] <- grocery(P = real_P[i], H = real_H[i])
}

initial_plan <- data.frame(
  xP = coded_P,
  xH = coded_H,
  P  = real_P,
  H  = real_H,
  Profit = response
)

cat("=== НАЧАЛЬНЫЙ ПЛАН ЭКСПЕРИМЕНТА ===\n")
print(initial_plan)

## -------------------------------
## Линейная аппроксимация отклика
## -------------------------------

linear_model <- lm(Profit ~ xP + xH + xP:xH, data = initial_plan)
contourPlot(linear_model, "xP", "xH", main = "Линейная аппроксимация")

coef_P <- coef(linear_model)["xP"]
coef_H <- coef(linear_model)["xH"]

grad_P <- coef_P / delta["P"]
grad_H <- coef_H / delta["H"]

grad_norm <- sqrt(grad_P^2 + grad_H^2)
grad_P <- grad_P / grad_norm
grad_H <- grad_H / grad_norm

## -------------------------------
## Движение в направлении роста
## -------------------------------

current_P <- start_center["P"]
current_H <- start_center["H"]
current_profit <- grocery(P = current_P, H = current_H)

trajectory <- data.frame(P = current_P, H = current_H, Profit = current_profit)

step_len <- 0.1

for (i in 1:30) {
  trial_P <- current_P + step_len * grad_P
  trial_H <- current_H + step_len * grad_H
  
  trial_P <- max(0.1, min(10, trial_P))
  trial_H <- max(50, min(200, trial_H))
  
  trial_profit <- grocery(P = trial_P, H = trial_H)
  
  if (trial_profit < current_profit) {
    step_len <- step_len * 0.5
    if (step_len < 0.01) break
    next
  }
  
  trajectory <- rbind(
    trajectory,
    data.frame(P = trial_P, H = trial_H, Profit = trial_profit)
  )
  
  current_P <- trial_P
  current_H <- trial_H
  current_profit <- trial_profit
}

cat("\n=== РЕЗУЛЬТАТ ГРАДИЕНТНОГО ПОДЪЁМА ===\n")
cat("Цена:", round(current_P, 2), 
    "Высота:", round(current_H), 
    "Прибыль:", round(current_profit, 1), "\n")

## -------------------------------
## Квадратичная модель отклика
## -------------------------------

local_center <- c(P = current_P, H = current_H)
local_step <- c(P = 0.1, H = 5)

xP_q <- c(-1,  1, -1,  1, -1.414,  1.414, 0, 0, 0)
xH_q <- c(-1, -1,  1,  1,  0,      0,    -1.414, 1.414, 0)

P_q <- local_center["P"] + xP_q * local_step["P"]
H_q <- local_center["H"] + xH_q * local_step["H"]

profit_q <- numeric(length(P_q))
for (i in seq_along(profit_q)) {
  profit_q[i] <- grocery(P = P_q[i], H = H_q[i])
}

quad_data <- data.frame(
  xP = xP_q,
  xH = xH_q,
  Profit = profit_q
)

quad_model <- lm(
  Profit ~ xP + xH + I(xP^2) + I(xH^2) + xP:xH,
  data = quad_data
)

contourPlot(quad_model, "xP", "xH", main = "Контурный график поверхности прибыли")

## -------------------------------
## Поиск максимума модели
## -------------------------------

b1  <- coef(quad_model)["xP"]
b2  <- coef(quad_model)["xH"]
b11 <- coef(quad_model)["I(xP^2)"]
b22 <- coef(quad_model)["I(xH^2)"]

xP_opt <- -b1 / (2 * b11)
xH_opt <- -b2 / (2 * b22)

P_opt <- local_center["P"] + xP_opt * local_step["P"]
H_opt <- local_center["H"] + xH_opt * local_step["H"]

P_opt <- max(0.1, min(10, P_opt))
H_opt <- max(50, min(200, H_opt))

profit_opt <- grocery(P = P_opt, H = H_opt)

## -------------------------------
## Итоговые результаты
## -------------------------------

cat("\n=== ОПТИМАЛЬНЫЕ ПАРАМЕТРЫ ===\n")
cat("Оптимальная цена:", round(P_opt, 2), "€\n")
cat("Оптимальная высота:", round(H_opt), "см\n")
cat("Максимальная прибыль:", round(profit_opt, 1), "€/час\n")
