library(ggplot2)

plot_bernstein <- function(dist_name, m = 20) {
  if (dist_name == "weibull") {
    F <- function(x) pweibull(x, shape = 2, scale = 3)
    b <- qweibull(0.999, shape = 2, scale = 3)

  } else if (dist_name == "lognormal") {
    F <- function(x) plnorm(x, meanlog = 0, sdlog = 0.5)
    b <- qlnorm(0.999, meanlog = 0, sdlog = 0.5)

  } else if (dist_name == "exponencial") {
    F <- function(x) pexp(x, rate = 1)
    b <- qexp(0.999, rate = 1)

  } else {
    stop("dist_name deve ser 'weibull', 'lognormal' ou 'exponencial'")
  }

  x <- seq(0, b, length.out = 500)
  y_real <- F(x)

  t <- x / b
  k <- 0:m
  Fk <- F(k / m * b)
  y_aprox <- sapply(t, function(ti) sum(Fk * dbinom(k, m, ti)))

  df <- data.frame(
    x = rep(x, 2),
    y = c(y_real, y_aprox),
    tipo = rep(c("FDA real", "FDA aproximada (Bernstein)"), each = length(x))
  )
  
  diff_abs <- abs(y_real - y_aprox)
  erro_integral <- sum(diff(x) * (diff_abs[-1] + diff_abs[-length(x)]) / 2)
  cat("EAI (", dist_name, ", m=", m, "): " , round(erro_integral, 4), "\n", sep = "")

  ggplot(df, aes(x = x, y = y, color = tipo)) +
    geom_line(linewidth = 1) +
    labs(title = paste0(dist_name, " (m = ", m, ")"),
         x = "x", y = "F(x)", color = "") +
    theme_minimal()
}

plot_bernstein("weibull", m = 20)
plot_bernstein("lognormal", m = 50)
plot_bernstein("exponencial", m = 45)
