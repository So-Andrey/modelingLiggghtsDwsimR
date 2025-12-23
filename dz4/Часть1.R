## -------------------------------
## Ввод экспериментальных данных
## -------------------------------

design_matrix <- data.frame(
  A = c(-1,  1,  1, -1, -1,  1, -1,  1),
  B = c(-1, -1,  1, -1, -1, -1,  1,  1),
  C = c(-1, -1, -1,  1,  1,  1,  1,  1),
  D = c( 1, -1,  1, -1,  1, -1, -1,  1),
  E = c( 1, -1, -1,  1, -1,  1, -1,  1),
  F = c( 1,  1, -1, -1, -1, -1,  1,  1),
  G = c(-1,  1,  1, -1,  1,  1, -1,  1),
  y = c(14.0, 16.8, 15.0, 15.4, 27.6, 24.0, 27.4, 22.6)
)

## -------------------------------
## Оценка линейной модели
## -------------------------------

lm_fit <- lm(y ~ ., data = design_matrix)

coef_summary <- summary(lm_fit)$coefficients
cat("Коэффициенты линейной модели:\n")
print(round(coef_summary, 3))

## -------------------------------
## Расчёт и ранжирование эффектов
## -------------------------------

main_effects <- coef(lm_fit)[-1]
effect_magnitude <- abs(main_effects)

ordered_effects <- sort(effect_magnitude, decreasing = TRUE)

cat("\nУпорядоченные эффекты факторов:\n")
for (k in seq_along(ordered_effects)) {
  cat(sprintf("%d) %s : %.3f\n",
              k,
              names(ordered_effects)[k],
              ordered_effects[k]))
}

## -------------------------------
## Построение диаграммы Парето
## -------------------------------

op <- par(no.readonly = TRUE)
par(mar = c(6, 4, 4, 5))

avg_level <- mean(ordered_effects)
bar_cols <- ifelse(ordered_effects > avg_level, "steelblue", "lightgray")

bp <- barplot(
  ordered_effects,
  names.arg = names(ordered_effects),
  col = bar_cols,
  las = 2,
  ylim = c(0, max(ordered_effects) * 1.25),
  ylab = "Абсолютная величина эффекта",
  main = "Парето-анализ эффектов факторов"
)

cum_share <- cumsum(ordered_effects) / sum(ordered_effects)

par(new = TRUE)
plot(
  bp, cum_share,
  type = "b",
  pch = 16,
  col = "red",
  axes = FALSE,
  xlab = "",
  ylab = "",
  ylim = c(0, 1)
)

axis(
  side = 4,
  at = seq(0, 1, 0.2),
  labels = paste0(seq(0, 100, 20), "%")
)
mtext("Накопленный вклад, %", side = 4, line = 3)

par(op)

## -------------------------------
## Выделение наиболее влиятельных факторов
## -------------------------------

important_factors <- names(ordered_effects)[ordered_effects > avg_level]

cat("\nФакторы с эффектом выше среднего значения:\n")
cat(paste(important_factors, collapse = ", "), "\n")
