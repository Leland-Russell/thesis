# fixed effects regression
update_beta = function (sigma2, X, XtX, p_var) {
  V = solve(XtX/sigma2 + p_var)
  mu = t(X) %*% y/sigma2
  rmvnorm(1, V %*% mu, V)
}
update_sigma = function (beta, X, n, a, b) {
  resid = y - X %*% beta
  1/rgamma(1, n/2 + a, rate = (1/b + 1/2 * (t(resid) %*% resid)))
}

# mixed-effects regression
sample_beta = function (
    alpha, sigma2_eps, 
    tau2,
    XtX, Xj, Xty, p, G
) {
  Gp = length(Xj)
  V = 1/sigma2_eps * XtX
  sum_Xjalphaj = rowSums(array(
    unlist(lapply(1:Gp, function (j) {colSums(Xj[[j]]) * alpha[j]})), dim = c(p,Gp)
  ))
  W = 1/sigma2_eps * (Xty - sum_Xjalphaj)
  # ^ is the same as
  #  lapply(1:G, function (j) {
  #    t(Xj[[j]]) %*% (yj[[j]] - alpha[j])
  #  }) |>
  #    unlist() |>
  #    array(dim = c(p,G)) |>
  #    rowSums()
  cov = solve(V + diag(1/tau2, p))
  rmvnorm(1, mean = cov %*% W, sigma = cov)
}

sample_alpha = function (
    beta, sigma2_eps, sigma2_alpha,
    a2, b2,
    Xj, nj, sum_yj
) {
  Gp = length(Xj)
  Sj2 = nj/sigma2_eps
  sum_linpred_j = unlist(lapply(1:Gp, function (j) {
    sum(Xj[[j]] %*% beta)
  }))
  mj = (sum_yj - sum_linpred_j)/sigma2_eps
  var = 1/(Sj2 + 1/sigma2_alpha)
  
  c(
    sapply(1:Gp, function (j) {
      rnorm(1, mj[j] * var[j], sqrt(var[j]))
    }),
    rnorm(G - Gp, 0, sqrt(b2^2/((a2-1)^2 * (a2-2)))) # sample from the prior for empty components
  )
}

sample_sigma2_eps = function (
    beta, alpha,
    a1, b1,
    Xj, n, yj
) {
  Gp = length(Xj)
  eps_j = lapply(1:Gp, function (j) {
    Xj[[j]] %*% beta + alpha[j] - yj[[j]]
  })
  SSE = unlist(eps_j) # temp
  SSE = t(SSE) %*% SSE
  1/rgamma(1, shape = a1 + n/2, rate = b1 + SSE/2)
}

sample_sigma2_alpha = function (
    alpha,
    a2, b2,
    G, nj
) {
  Gp = length(nj != 0)
  1/rgamma(1, shape = a2 + Gp/2, rate = b2 + (t(alpha) %*% alpha)/2)
}

sample_beta = function (
    alpha, sigma2_eps, 
    tau2,
    XtX, Xj, Xty, p, G
) {
  Gp = length(Xj)
  V = 1/sigma2_eps * XtX
  sum_Xjalphaj = rowSums(array(
    unlist(lapply(1:Gp, function (j) {colSums(Xj[[j]]) * alpha[j]})), dim = c(p,Gp)
  ))
  W = 1/sigma2_eps * (Xty - sum_Xjalphaj)
  # ^ is the same as
#  lapply(1:G, function (j) {
#    t(Xj[[j]]) %*% (yj[[j]] - alpha[j])
#  }) |>
#    unlist() |>
#    array(dim = c(p,G)) |>
#    rowSums()
  cov = solve(V + diag(1/tau2, p))
  rmvnorm(1, mean = cov %*% W, sigma = cov)
}

sample_alpha = function (
  beta, sigma2_eps, sigma2_alpha,
  a2, b2,
  Xj, nj, sum_yj
) {
  Gp = length(Xj)
  Sj2 = nj/sigma2_eps
  sum_linpred_j = unlist(lapply(1:Gp, function (j) {
    sum(Xj[[j]] %*% beta)
  }))
  mj = (sum_yj - sum_linpred_j)/sigma2_eps
  var = 1/(Sj2 + 1/sigma2_alpha)
  
  c(
    sapply(1:Gp, function (j) {
      rnorm(1, mj[j] * var[j], sqrt(var[j]))
    }),
    rnorm(G - Gp, 0, sqrt(b2^2/((a2-1)^2 * (a2-2)))) # sample from the prior for empty components
  )
}

sample_sigma2_eps = function (
  beta, alpha,
  a1, b1,
  Xj, n, yj
) {
  Gp = length(Xj)
  eps_j = lapply(1:Gp, function (j) {
    Xj[[j]] %*% beta + alpha[j] - yj[[j]]
  })
  SSE = unlist(eps_j) # temp
  SSE = t(SSE) %*% SSE
  1/rgamma(1, shape = a1 + n/2, rate = b1 + SSE/2)
}

sample_sigma2_alpha = function (
  alpha,
  a2, b2,
  G, nj
) {
  Gp = length(nj != 0)
  1/rgamma(1, shape = a2 + Gp/2, rate = b2 + (t(alpha) %*% alpha)/2)
}

# use the same data but don't provide groups
sample_z = function (
  mixweights, beta, alpha, sigma2_eps,
  y, X, n, G
) {
  sapply(1:n, function (i) {
    #liks = mixweights + dnorm(y[i], c(X[i,] %*% beta) + alpha, sd = sigma2_eps, log = T)
    liks = dnorm(y[i], c(X[i,] %*% beta) + alpha, sd = sqrt(sigma2_eps), log = T) + mixweights
#    which.max(liks)
    sample(1:G, 1, prob = exp(liks - logSumExp(liks)))
  })
}

sample_mixweights = function (
  delta, 
  nj, G
) {
  mixweights = log(rdirichlet(1, delta + nj))
  mixweights[is.infinite(mixweights)] <- -10 # exp(-10) probability is sufficiently low probably
  mixweights
}