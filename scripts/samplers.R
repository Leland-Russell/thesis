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

compute_Xj = function (G, groups, X, order = 1:G) {
  lapply(1:G, function (j) {
    idx = which(groups == order[j])
    if (!any(idx)) {
      return (NULL)
    } else {
      matrix(X[idx,], ncol = ncol(X))
    }
  })
}

compute_nj = function (Xj) {
  sapply(Xj, function (xj) {
    if (!is.null(xj)) {
      return (nrow(xj))
    } else {
      return (0)
    }
  })
}

compute_yj = function (G, groups, y, order = 1:G) {
  lapply(1:G, function (j) {
    idx = which(groups == order[j])
    if (!any(idx)) {
      return (NULL)
    } else {
      y[idx]
    }
  })
}

compute_sum_yj = function (yj) {
  sapply(yj, function (yj) {
    if (!is.null(yj)) {
      return (sum(yj))
    } else {
      return (0)
    }
  })
}

sample_beta = function (
    alpha, sigma2_eps, 
    tau2,
    XtX, Xj, Xty, p, G
) {
  V = 1/sigma2_eps * XtX
  sum_Xjalphaj = rowSums(array(
    unlist(lapply(1:G, function (j) {
      if (!is.null(Xj[[j]])) {
        return (colSums(Xj[[j]]) * alpha[j])
      } else {
        return (rep(0, p))
      }
    })), dim = c(p,G)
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
  mvtnorm::rmvnorm(1, mean = cov %*% W, sigma = cov)
}

sample_alpha = function (
  beta, sigma2_eps, sigma2_alpha, G,
  a2, b2,
  nj, sum_yj, Xj
) {
  Sj2 = nj/sigma2_eps
  sum_linpred_j = sapply(1:G, function (j) {
    if (!is.null(Xj[[j]])) {
      return (sum(Xj[[j]] %*% beta))
    } else {
      return (0)
    }
  })
  mj = (sum_yj - sum_linpred_j)/sigma2_eps
  var = 1/(Sj2 + 1/sigma2_alpha)
  
  rnorm(G, mj * var, sqrt(var))
}

sample_sigma2_eps = function (
  yminusXbeta, alpha, groups,
  a1, b1,
  n
) {
  G = length(yj)
  eps = yminusXbeta - alpha[groups]
  SSE = t(eps) %*% eps
  1/rgamma(1, shape = a1 + n/2, rate = b1 + SSE/2)
}

sample_sigma2_alpha = function (
  alpha,
  a2, b2,
  G, nj
) {
  1/rgamma(1, shape = a2 + G/2, rate = b2 + sum(alpha^2)/2)
}

# use the same data but don't provide groups
sample_z = function (
  mixweights, yminusXbeta, alpha, sigma2_eps,
  n, G
) {
  
  sapply(1:n, function (i) {
    liks = dnorm(yminusXbeta[i], alpha, sd = sqrt(sigma2_eps), log = T) + mixweights
#    which.max(liks)
    sample(1:G, 1, prob = exp(liks - logSumExp(liks)))
    # normally wouldn't need logSumExp in the above, but in the case where we have
    # very bad initial values (or current parameters) we may encounter an error otherwise
  })
}

sample_mixweights = function (
  delta, 
  nj, G = length(nj)
) {
  mixweights = log(rdirichlet(1, delta + nj))
  mixweights[is.infinite(mixweights)] <- -10 # exp(-10) probability is sufficiently low probably
  mixweights
}

split_merge = function (
  mixweights, yminusXbeta, alpha, G, sigma2_eps, sigma2_alpha, groups,
  Gmax, a1, b1, a2, b2, delta, tau2,
  n, p
) {
  if (G == 2 || (G < Gmax && runif(1) <= 0.5)) {
    ret = split(
      mixweights, yminusXbeta, alpha, G, sigma2_eps, sigma2_alpha, groups,
      a1, b1, a2, b2, delta, tau2,
      n, p
    )
  } else {
    ret = merge(
      mixweights, yminusXbeta, alpha, G, sigma2_eps, sigma2_alpha, groups,
      a1, b1, a2, b2, delta, tau2,
      n, p
    )
  }
  ret = ret
}

get_p_Z_alloc = function (
  j, yminusXbeta, alpha_j12, weight_j12, sigma2_eps, groups, n, G
) {
  
  gidx = groups == j
  alloc_probs = array(0, c(n,2))
  if (sum(gidx) == 0) {
    return (alloc_probs)
  }
  alloc_probs[gidx,] <- 
    cbind(
      dnorm(yminusXbeta[gidx], alpha_j12[1], sqrt(sigma2_eps), log = T),
      dnorm(yminusXbeta[gidx], alpha_j12[2], sqrt(sigma2_eps), log = T)
    )
  alloc_probs[gidx,] = t(t(alloc_probs[gidx,]) + weight_j12)
  if (sum(gidx) == 1) {
    alloc_probs[gidx,] = alloc_probs[gidx,] - matrixStats::logSumExp(alloc_probs[gidx,])
  } else {
    alloc_probs[gidx,] = alloc_probs[gidx,] - matrixStats::rowLogSumExps(alloc_probs[gidx,])
  }
  return (alloc_probs)
}

realloc_group_j12 = function (
  groups, n, alloc_probs, j
) {
  
  sapply(1:n, function (i) {
    if (groups[i] > j) {
      groups[i]+1
    } else if (groups[i] < j) {
      groups[i]
    } else {
      sample(j+0:1, 1, prob = exp(alloc_probs[i,]))
    }
  })
}

sm_prob = function (
    G, new_G,
    j,
    alpha, new_alpha,
    groups, new_groups,
    alpha_j, split_alpha_j,
    mixweights, new_mixweights,
    w1, w2,
    yminusXbeta, sigma2_eps, sigma2_alpha,
    delta,
    P_alloc
) {
  
  # A for the split move
  # so new_G = G+1, etc.
  old_lik = sum(dnorm(yminusXbeta[groups == j], alpha[j], sqrt(sigma2_eps), log = T))
  new_lik = 
    sum(dnorm(yminusXbeta[groups == j], new_alpha[j], sqrt(sigma2_eps), log = T)) +
    sum(dnorm(yminusXbeta[groups == j+1], new_alpha[j+1], sqrt(sigma2_eps), log = T))
  
  old_prior = 
    dnorm(alpha_j, 0, sqrt(sigma2_alpha), log = T) +
    log(ddirichlet(exp(mixweights), rep(delta, G))) +
    sum(groups == j) * mixweights[j]
  new_prior =
    sum(dnorm(split_alpha_j, 0, sqrt(sigma2_alpha), log = T)) +
    log(ddirichlet(exp(new_mixweights), rep(delta, new_G))) +
    log(new_G) +
    (sum(new_groups == j) * new_mixweights[j] +
     sum(new_groups == j+1) * new_mixweights[j+1])
    
  
  group_mask = new_groups == j | new_groups == (j+1)
  proposal = -(
    sum(dbeta(c(w1, w2), 2, 2, log = T)) +
    P_alloc
  )
  
  x = c(exp(mixweights[j]), alpha[j], w1-1, w2)
  # if w1 is very close to one, then it may exceed one during the numerical
  # derivative, causing an error. But we know that w1-1 is always less than zero,
  # so we can subtract one and add one later (doesn't change the derivative)
  # and say that w1-1 < 0
  jac = jacobian(
    func = function (x) {
      x[3] = x[3] + 1
      pj1 = x[1] * x[3]
      pj2 = x[1] * (1-x[3])
      c(
        pj1, pj2, 
        x[2] - x[4] * sqrt(pj1/pj2 * sigma2_alpha),
        x[2] + x[4] * sqrt(pj2/pj1 * sigma2_alpha)
      )
    },
    side = c(1,NA,-1,1),
    x = x
  )
  jac = log(abs(det(jac)))
  
  if (is.nan(jac)) {
    browser()
  }
  
  new_lik - old_lik +
    new_prior - old_prior +
    proposal +
    jac
}

split = function (
  mixweights, yminusXbeta, alpha, G, sigma2_eps, sigma2_alpha, groups,
  a1, b1, a2, b2, delta, tau2,
  n, p
) {
  
  j = sample(G, 1)
  w1 = rbeta(1,2,2)
  w2 = rbeta(1,2,2)
  
  weight_j1 = mixweights[j] + log(w1)
  weight_j2 = mixweights[j] + log((1 - w1))
  
  alpha_j1 = alpha[j] - w2 * sqrt(sigma2_alpha * weight_j1/weight_j2)
  alpha_j2 = alpha[j] + w2 * sqrt(sigma2_alpha * weight_j2/weight_j1)
  
  if (alpha_j1 > alpha_j2) { # swap them
    tmp = alpha_j2
    alpha_j2 = alpha_j1
    alpha_j1 = tmp
    
    tmp = weight_j2
    weight_j2 = weight_j1
    weight_j1 = tmp
  }
  
  new_alpha = c(alpha[1:j], alpha[j:G])
  new_alpha[j] = alpha_j1
  new_alpha[j+1] = alpha_j2
  
  new_weight = c(mixweights[1:j], mixweights[j:G])
  new_weight[j] = weight_j1
  new_weight[j+1] = weight_j2
  
  if (any((sort(new_alpha)) != new_alpha)) {
    fail = T
    A = -Inf # something for which runif(1) > exp(A) (almost surely)
  } else {
    idx = sort(new_alpha, index.return = TRUE)$ix
    new_alpha = new_alpha[idx]
    new_weight = new_weight[idx]
    
    alloc_probs = get_p_Z_alloc(
      j, yminusXbeta, c(alpha_j1, alpha_j2), c(weight_j1, weight_j2), sigma2_eps,
      groups, n, G
    )
    new_groups = realloc_group_j12(
      groups, n, alloc_probs, j
    )
    
    P_alloc = sum(sapply(1:n, function (i) {
      if (groups[i] == j) {
        alloc_probs[i,new_groups[i]-j+1]
      } else {
        0
      }
    }))
    
    A = sm_prob(
      G, G+1, j,
      alpha, new_alpha,
      groups, new_groups,
      alpha[j], c(alpha_j1, alpha_j2),
      mixweights, new_weight,
      w1, w2,
      yminusXbeta, sigma2_eps, sigma2_alpha,
      delta, P_alloc
    )
  }
  
  if (!is.infinite(A) && runif(1) < exp(A)) { # accept
    return (list(
#      loglik = new_lik + (prior_alpha_j12 + prior_weights_j12 - sum(log(1:(G+1)))),
      groups = new_groups,
      weights = new_weight,
      alpha = new_alpha
    ))
  } else { # reject
    return (list(
#      loglik = old_lik + prior_alpha_j + prior_weights - sum(log(1:G)),
      groups = groups,
      weights = mixweights,
      alpha = alpha
    ))
  }
}

merge = function (
  mixweights, yminusXbeta, alpha, G, sigma2_eps, sigma2_alpha, groups,
  a1, b1, a2, b2, delta, tau2,
  n, p
) {
  
  j = sample(G-1, 1)
  
  
  new_weight = mixweights[-j]
  new_weight[j] = logSumExp(mixweights[j+0:1])
  new_weight = new_weight - logSumExp(new_weight)
  
  new_alpha = alpha[-j]
  new_alpha[j] = (exp(mixweights[j]) * alpha[j] + 
    exp(mixweights[j+1]) * alpha[j+1])/exp(new_weight[j])
    
  w1 = exp(mixweights[j] - new_weight[j])
  w2 = exp(1/2 * (mixweights[j] + mixweights[j+1]) - new_weight[j]) * 
    (alpha[j+1] - alpha[j])/sqrt(sigma2_eps)
  
  if (w2 > 1) {
    A = -Inf
  } else {
    new_groups = groups # collapse j1 and j2 into j
    new_groups[new_groups == j+1] = j
    new_groups[new_groups > j] = new_groups[new_groups > j] - 1
    
    alloc_probs = get_p_Z_alloc(
      j = j, yminusXbeta = yminusXbeta, alpha_j12 = c(alpha[j], alpha[j+1]),
      weight_j12 = c(mixweights[j], mixweights[j+1]),
      sigma2_eps = sigma2_eps, groups = new_groups, n = n, G = G+1
    ) |> try()
    
    if (inherits(alloc_probs, "try-error")) {
      browser()
    }
    
    P_alloc = sum(sapply(1:n, function (i) {
      if (new_groups[i] == j) {
        alloc_probs[i,groups[i]-j+1]
      } else {
        0
      }
    }))
    
    A = -sm_prob(
      G-1, G, j,
      new_alpha, alpha,
      new_groups, groups,
      new_alpha[j], c(alpha[j], alpha[j+1]),
      new_weight, mixweights,
      w1, w2,
      y - X %*% beta, sigma2_eps, sigma2_alpha,
      delta, P_alloc
    )
  }
  
  if (!is.infinite(A) && runif(1) < exp(A)) { # accept
    return (list(
#      loglik = new_lik + (prior_new_alpha + prior_new_weights - sum(log(1:(G-1)))),
      groups = new_groups,
      weights = new_weight,
      alpha = new_alpha
    ))
  } else { # reject
    return (list(
#      loglik = old_lik + prior_alpha_j + prior_weights - sum(log(1:G)),
      groups = groups,
      weights = mixweights,
      alpha = alpha
    ))
  }
}

birth_death = function (
  mixweights, alpha, G, sigma2_alpha, sigma2_eps, groups,
  Gmax, a2, b2, delta, yminusXbeta,
  n, p, nj
) {
  Gempty = sum(nj == 0) + (G - length(nj))
  
  if (G == Gmax && Gempty == 0) {
    ret = list(
      weights = mixweights,
      alpha = alpha
    )
  } else if (G == 2 || Gempty == 0 || (G < Gmax && runif(1) <= 0.5)) {
    ret = birth(
      mixweights = mixweights, alpha = alpha, G = G, sigma2_alpha = sigma2_alpha,
      sigma2_eps = sigma2_eps, groups = groups, Gmax = Gmax, a2 = a2, b2 = b2, delta = delta,
      yminusXbeta = yminusXbeta, n = n, p = p, Gempty = Gempty
    )
  } else {
    ret = death(
      mixweights = mixweights, alpha = alpha, G = G, sigma2_alpha = sigma2_alpha,
      sigma2_eps = sigma2_eps, groups = groups, Gmax = Gmax, a2 = a2, b2 = b2, delta = delta,
      yminusXbeta = yminusXbeta, n = n, p = p, Gempty = Gempty, nj = nj
    )
  }
  ret = ret
}

bd_alloc_probs = function (
  j, alpha, weight, yminusXbeta,
  sigma2_eps, n, G, j123, gidx
) {

  alloc_probs = array(0, c(n, length(j123)))
  
  if (sum(gidx) == 0) {
    return (alloc_probs)
  }
  for (k in j123) {
    alloc_probs[gidx,which(j123 == k)] <-
        dnorm(yminusXbeta[gidx], alpha[k], sqrt(sigma2_eps), log = T)
  }
  alloc_probs[gidx,] = t(t(alloc_probs[gidx,]) + weight[j123])
  if (sum(gidx) == 1) {
    alloc_probs[gidx,] = alloc_probs[gidx,] - matrixStats::logSumExp(alloc_probs[gidx,])
  } else {
    alloc_probs[gidx,] = alloc_probs[gidx,] - matrixStats::rowLogSumExps(alloc_probs[gidx,])
  }
  return (alloc_probs)
}

bd_realloc = function (
  groups, n, alloc_probs, j123
) {
  sapply(1:n, function (i) {
    if (groups[i] %in% j123) {
      sample(1:ncol(alloc_probs), 1, prob = exp(alloc_probs[i,]))
    } else {
      groups[i]
    }
  })
}

bd_prob = function (
  mixweights, new_mixweights,
  G, new_G,
  sigma2_alpha, sigma2_eps,
  alpha, new_alpha,
  groups, new_groups,
  w1, Gempty,
  Gmax, a2, b2, delta,
  yminusXbeta, n, p, gidx, j123,
  P_alloc, P_unalloc
) {
  
  # doing the birth proposal
  # death proposal is 1/A
  
  lik_ratio = 
    sum(dnorm(yminusXbeta[gidx], new_alpha[new_groups[gidx]], sqrt(sigma2_eps), log = T)) - 
    sum(dnorm(yminusXbeta[gidx], alpha[groups[gidx]], sqrt(sigma2_eps), log = T))
  
  new_prior_z = sum(sapply(1:new_G, function (j) {
    (new_groups == j) * new_mixweights[j]
  }))
  prior_z = sum(sapply(1:G, function (j) {
    (groups == j) * mixweights[j]
  }))
  
  prior_ratio =
    log(ddirichlet(exp(new_mixweights), rep(delta, new_G))) +
    log(new_G) +
    new_prior_z -
    log(ddirichlet(exp(mixweights), rep(delta, G))) -
    prior_z
  
  proposal_density =
    -log(Gempty+1) -
    dbeta(w1, delta, delta * G, log = T) -
    P_alloc + P_unalloc
  
  
  # this is the jacobian
  jac = G * log(1-w1)
  # we could also numerically estimate the jacobian as below:
#  x = c(exp(mixweights), w1) # no need to include w2, identity map
#  jac = jacobian(
#    func = function (x) {
#      c((1-x[G+1])*x[1:G], x[G+1])
#    },
#    side = c(rep(1, length(mixweights)+1)),
#    x = x
#  )
#  
#  jac = log(abs(det(jac)))
  
  lik_ratio + prior_ratio + proposal_density + jac # proposal probability
}

birth = function (
  mixweights, alpha, G, sigma2_alpha, groups,
  Gmax, a2, b2, delta, yminusXbeta, sigma2_eps,
  X, y, n, p, Gempty
) {
  w1 = rbeta(1, 1, G)
  w2 = rnorm(1, 0, sqrt(sigma2_alpha))
  insert_loc = which(alpha > w2)[1]
  if (!is.na(insert_loc)) {
    new_alpha = c(alpha[1:insert_loc], alpha[insert_loc:G])
    new_alpha[insert_loc] = w2
    
    new_mixweights = c(mixweights[1:insert_loc], mixweights[insert_loc:G]) + log(1-w1)
    new_mixweights[insert_loc] = log(w1)
    
    new_groups = groups
    for (i in G:(insert_loc)) { # since inset_loc !is.na, this is well formed
      new_groups[new_groups == i] = i+1
    }
  } else {
    new_alpha = c(alpha, w2)
    new_mixweights = c(mixweights - log(1-w1), log(w1))
    
    new_mixweights = c(mixweights + log(1-w1), log(w1))
    
    new_groups = groups
    insert_loc = G+1
  }
    
  gidx = (new_groups == insert_loc-1) | (new_groups == (insert_loc+1))
  j123 = max(1, insert_loc-1):min(G+1, insert_loc+1)
  
  alloc_probs = bd_alloc_probs(
    j = insert_loc, alpha = new_alpha, weight = new_mixweights,
    yminusXbeta = yminusXbeta,
    sigma2_eps = sigma2_eps, n = n, G = G + 1, j123 = j123, gidx = gidx
  )
  new_groups = bd_realloc(
    new_groups, n, alloc_probs, j123 = j123
  )
  
  P_alloc = sum(sapply(1:n, function (i) {
    if (new_groups[i] %in% j123) {
      alloc_probs[i,new_groups[i]-min(j123)+1]
    } else {
      0
    }
  }))
  
  P_unalloc = alloc_probs[,-which(j123 == insert_loc)]
  if (length(j123) == 2) {
    P_unalloc = 0
  } else {
    P_unalloc = P_unalloc - matrixStats::rowLogSumExps(P_unalloc)
    P_unalloc = sum(sapply(1:n, function (i) {
      if (new_groups[i] %in% j123) {
        P_unalloc[i,groups[i]-min(j123)+1] # this line is suspect
      } else {
        0
      }
    }))
  }
  
  A = bd_prob (
    mixweights = mixweights, new_mixweights,
    G = G, new_G = G+1,
    sigma2_alpha = sigma2_alpha, sigma2_eps = sigma2_eps,
    alpha = alpha, new_alpha = new_alpha,
    groups = groups, new_groups = new_groups,
    w1 = w1, Gempty = Gempty,
    Gmax = Gmax, a2 = a2, b2 = b2, delta = delta,
    yminusXbeta, n = n, p = p, gidx = gidx, j123 = j123, 
    P_alloc = P_alloc, P_unalloc = P_unalloc
  )
  
  
  if (!is.infinite(A) && runif(1) < exp(A)) {
  
    return (list(
      weights = new_mixweights,
      alpha = new_alpha,
      groups = new_groups
    ))
  } else {
    return (list(
      weights = mixweights,
      alpha = alpha,
      groups = groups
    ))
  }
}

death = function (
  mixweights, alpha, G, sigma2_alpha, sigma2_eps, groups,
  Gmax, a2, b2, delta,
  yminusXbeta, n, p, Gempty, nj
) {
  j = sample(Gempty, 1)
  k = 0
  for (i in 1:G) {
    if (nj[i] == 0) {
      k = k+1
      if (j == i) {
        break
      }
    }
  }
  
  w1 = exp(mixweights[k])
  new_mixweights = mixweights[-k] - logSumExp(mixweights[-k])
  new_alpha = alpha[-k]
    
  new_groups = groups
  if (k < G) {
    for (i in (k+1):G) {
      new_groups[groups == i] = i-1
    }
  }
  new_G = G-1
  
  j123 = max(k-1, 1):min(k+1, G)
  gidx = groups == k-1 | groups == k+1
  
  alloc_probs = bd_alloc_probs(
    j = k, alpha = alpha, weight = mixweights,
    yminusXbeta = yminusXbeta,
    sigma2_eps = sigma2_eps, n = n, G = G + 1, j123 = j123, gidx = gidx
  )
  
  P_alloc = sum(sapply(1:n, function (i) {
    if (groups[i] %in% j123) {
      alloc_probs[i,groups[i]-min(j123)+1]
    } else {
      0
    }
  }))
  
  P_unalloc = alloc_probs[,-which(j123 == k)]
  if (length(j123) == 2) {
    P_unalloc = 0
  } else {
    P_unalloc = P_unalloc - matrixStats::rowLogSumExps(P_unalloc)
    P_unalloc = sum(sapply(1:n, function (i) {
      if (groups[i] %in% j123) {
        P_unalloc[i,new_groups[i]-min(j123)+1] # this line is suspect
      } else {
        0
      }
    }))
  }
  
  
  # bd_prob is defined for the birth case, in this case, then inverse
  # so we act as though we just created the new component with w1, w2 from
  # new_alpha and new_mixweights
  A = -bd_prob (
    new_mixweights = mixweights, mixweights = new_mixweights,
    G = G-1, new_G = G, 
    sigma2_alpha = sigma2_alpha, sigma2_eps = sigma2_eps,
    alpha = new_alpha, new_alpha = alpha,
    groups = new_groups, new_groups = groups,
    w1 = w1, Gempty = Gempty-1,
    Gmax = Gmax, a2 = a2, b2 = b2, delta = delta,
    yminusXbeta = yminusXbeta, n = n, p = p, gidx, j123,
    P_alloc = P_alloc, P_unalloc = P_unalloc
  )
  
  if (runif(1) < exp(A)) {
    return (list(
      weights = new_mixweights,
      alpha = new_alpha,
      groups = new_groups
    ))
  } else {
    return (list(
      weights = mixweights,
      alpha = alpha,
      groups = groups
    ))
  }
}

inverse_gamma_var = function (a,b) {
  return (b^2/((a-1)^2 * (a-2)))
}
