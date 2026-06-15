library(rstan)
mod1 = stan_model(model_code = "
data {
  int<lower=1> N;                // número de observações
  int<lower=1> m;                // grau de Bernstein
  vector<lower=0,upper=1>[N] y;  // resposta escalada para [0,1]
  array[N] int<lower=0,upper=1> x; // covariável binária
}

parameters {
  simplex[m] w0;   // pesos para grupo x=0
  simplex[m] w1;   // pesos para grupo x=1
}

model {
  for (i in 1:N) {
    
    vector[m] log_comp;
    
    for (k in 1:m) {
      
      if (x[i] == 0)
        log_comp[k] =
          log(w0[k]) +
          beta_lpdf(y[i] | k, m-k+1);
      
      else
        log_comp[k] =
          log(w1[k]) +
          beta_lpdf(y[i] | k, m-k+1);
    }
    
    target += log_sum_exp(log_comp);
  }
}
")


set.seed(123)
N <- 300
x <- rbinom(N, 1, 0.5)
y <- numeric(N)

y[x == 0] <- rbeta(sum(x == 0), 2, 6)
y[x == 1] <- rbeta(sum(x == 1), 5, 2)

# grau de Bernstein
m <- 10

stan_data <- list(
  N = N,
  m = m,
  y = y,
  x = x
)

fit <- sampling(mod1, chains = 2, iter = 5000, seed = 123, data = stan_data)

fit = optimizing(mod, data = stan_data)

plot(fit, pars = c("w0","w1"))


post <- rstan::extract(fit)

# log-posterior já salvo pelo Stan
log_p <- get_logposterior(fit)

# índice da moda (MAP)
map_index <- lapply(log_p, which.max) |> unlist()

w0_map <- post$w0[map_index[1], ]
w1_map <- post$w1[map_index[2], ]

