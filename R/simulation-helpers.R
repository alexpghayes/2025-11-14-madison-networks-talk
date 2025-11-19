# random orthogonal matrix from Haar measure (uniform over orthogonal matrices)
rortho <- function(n) {
  Z <- matrix(rnorm(n * n), nrow = n, ncol = n)
  qr.Q(qr(Z))
}


get_estimates <- function(ard_data, sim_params) {
  khat <- min(
    sim_params$k,
    sim_params$num_good_traits + sim_params$num_bad_traits
  )
  s_ard <- svd(ard_data$Y, khat)
  s_a <- irlba(ard_data$A, sim_params$k)

  Y <- as.matrix(ard_data$Y) # cast from dgeMatrix

  spectrum_degree <- estimate_spectrum_degree(s_ard$u, rowSums(ard_data$A))
  spectrum_ard <- estimate_spectrum_ard(s_ard$u, ard_data$traits, ard_data$Y)

  Q <- rortho(khat)
  spectrum_qard <- estimate_spectrum_ard(
    s_ard$u %*% Q,
    ard_data$traits,
    ard_data$Y
  )
  spectrum_geig <- estimate_spectrum_geig(s_ard$u, ard_data$traits, ard_data$Y)
  spectrum_pseudo <- estimate_spectrum_pseudo(s_ard$u, ard_data$traits, Y)

  list(
    s_ard = s_ard,
    s_a = s_a,
    spectrum_degree = spectrum_degree,
    spectrum_ard = spectrum_ard,
    spectrum_qard = spectrum_qard,
    spectrum_geig = spectrum_geig,
    spectrum_pseudo = spectrum_pseudo
  )
}

get_pilot_traits <- function(ard_data) {
  A <- ard_data$A
  traits <- ard_data$traits

  cf <- cca_full(A, traits)
  # ca <- cca_ase(A, traits, dhat = cf$rank_estimate)

  dhat <- max(2, cf$rank_estimate)

  gl <- grplasso_select(A, traits, dhat = dhat)

  marginal_cfs <- map_dfr(1:ncol(traits), \(j) {
    cca_full(A, traits[, j, drop = FALSE])
  })

  list(
    cf = cf,
    # ca = ca,
    marginal_cf = marginal_cfs,
    gl = gl
  )
}

elementwise_mse <- function(true_mat, est_mat, nnz = NULL) {
  denom <- nnz

  if (is.null(nnz)) {
    denom <- prod(dim(true_mat))
  }

  norm(true_mat - est_mat, type = "F")^2 / denom
}

spectrum_loss <- function(est, true) {
  # spectral loss but without casting to matrices
  max(abs(true - est))
}

calculate_loss <- function(
  estimates,
  ard_data,
  sim_params
) {
  s_pop <- ard_data$s_pop
  s_a <- estimates$s_a
  s_ard <- estimates$s_ard
  nnz <- nnzero(ard_data$A)

  spectrum_ard <- estimates$spectrum_ard
  spectrum_qard <- estimates$spectrum_qard
  spectrum_degree <- estimates$spectrum_degree
  spectrum_geig <- Re(estimates$spectrum_geig)
  spectrum_pseudo <- estimates$spectrum_pseudo

  P <- tcrossprod(s_pop$u %*% diag(s_pop$d), s_pop$v)
  Phat <- tcrossprod(s_a$u %*% diag(s_a$d), s_a$v)

  sin_theta_loss <- subspace_loss(s_pop$u, s_ard$u)
  snr <- subspace_loss(s_pop$u, svd(ard_data$traits)$u)

  Ptilde_degree <- tcrossprod(s_ard$u %*% diag(spectrum_degree), s_ard$u)
  Ptilde_ard <- tcrossprod(s_ard$u %*% diag(spectrum_ard), s_ard$u)
  # random Q only used for spectrum estimator, U not rotated here!
  Ptilde_qard <- tcrossprod(s_ard$u %*% diag(spectrum_qard), s_ard$u)
  Ptilde_geig <- tcrossprod(s_ard$u %*% diag(spectrum_geig), s_ard$u)
  Ptilde_pseudo <- tcrossprod(s_ard$u %*% diag(spectrum_pseudo), s_ard$u)

  spectrum_loss_a <- spectrum_loss(s_a$d, s_pop$d)
  spectrum_loss_degree <- spectrum_loss(spectrum_degree, s_pop$d)
  spectrum_loss_ard <- spectrum_loss(spectrum_ard, s_pop$d)
  spectrum_loss_qard <- spectrum_loss(spectrum_qard, s_pop$d)
  spectrum_loss_geig <- spectrum_loss(spectrum_geig, s_pop$d)
  spectrum_loss_pseudo <- spectrum_loss(spectrum_pseudo, s_pop$d)

  list(
    kappa_w = kappa(ard_data$traits),
    signal_noise_ratio = snr,
    sin_theta_loss = sin_theta_loss,

    p_minus_phat = elementwise_mse(P, Phat, nnz = nnz),
    p_minus_ptilde_degree = elementwise_mse(P, Ptilde_degree, nnz = nnz),
    p_minus_ptilde_ard = elementwise_mse(P, Ptilde_ard, nnz = nnz),
    p_minus_ptilde_qard = elementwise_mse(P, Ptilde_qard, nnz = nnz),
    p_minus_ptilde_geig = elementwise_mse(P, Ptilde_geig, nnz = nnz),
    p_minus_ptilde_pseudo = elementwise_mse(P, Ptilde_pseudo, nnz = nnz),

    spectrum_loss_a = spectrum_loss_a,
    spectrum_loss_degree = spectrum_loss_degree,
    spectrum_loss_ard = spectrum_loss_ard,
    spectrum_loss_qard = spectrum_loss_qard,
    spectrum_loss_geig = spectrum_loss_geig,
    spectrum_loss_pseudo = spectrum_loss_pseudo,
    spectrum_loss_true = ard_data$s_pop$d[1],

    n = sim_params$n,
    k = sim_params$k,
    corr = sim_params$corr,
    rep = sim_params$rep,
    num_good_traits = sim_params$num_good_traits,
    num_bad_traits = sim_params$num_bad_traits,
    nnz = nnz
  )
}


#' Spectral norm of the sin Theta distance between column spaces of A and B
#'
#' @param A `[matrix]` does not need to be column normalized
#' @param B `[matrix]` with same dimension as `A`, does not need to be column normalized
#'
#' @reference Cai, T. Tony, and Anru Zhang. “Rate-Optimal Perturbation Bounds for Singular
#'   Subspaces with Applications to High-Dimensional Statistics.” The Annals of Statistics
#'   46, no. 1 (2018): 60–89. https://doi.org/10.1214/17-AOS1541.
# sin_theta_distance <- function(A, B) {

#   s_A <- svd(A)
#   s_B <- svd(B)

#   u_A <- s_A$u
#   u_B <- s_B$u

#   s <- svd(crossprod(u_A, u_B))

# }

subspace_loss <- function(u, v) {
  # see [1] Vu and Lei 2013 section 2.3
  # and [2] Rohe, Chatterjee, Yu 2011 Annals of Statistics page 1908
  u <- normalize.cols(u, tol = 1e-10)
  v <- normalize.cols(v, tol = 1e-10)
  s <- svd(crossprod(u, v))
  ncol(u) - sum(s$d^2)
}
