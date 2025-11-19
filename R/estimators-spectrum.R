# TODO: document

#' @param degree TODO is this a  vector or a matrix? i think vector
#' @param U left singular vectors from svd of ARD data
estimate_spectrum_degree <- function(U, degree) {
  k <- ncol(U)

  # TODO: check: both of these should 1 x k row vectors?
  A <- crossprod(degree, U)
  B <- t(colSums(U))

  if (!all(dim(A) == dim(B))) {
    stop("Matrices A and B must have the same dimensions")
  }

  # old: Gemini says this is a bug
  # numerator <- colSums(A * B)
  numerator <- A[1, ] * B
  denominator <- colSums(B * B)

  s <- numeric(k)
  nonzero <- denominator != 0
  s[nonzero] <- numerator[nonzero] / denominator[nonzero]
  s
}

#' @param traits `[matrix]` TODO num_nodes by num_traits
#' @param U `[matrix]` left singular vectors from svd of ARD data num_nodes by num_traits
#' @param Y `[matrix]` left singular vectors from svd of ARD data num_nodes by num_traits
estimate_spectrum_ard <- function(U, traits, Y) {
  k <- ncol(U)

  A <- crossprod(U, Y)
  B <- crossprod(U, traits)

  if (!all(dim(A) == dim(B))) {
    stop("Matrices A and B must have the same dimensions")
  }

  numerator <- rowSums(A * B)
  denominator <- rowSums(B * B)

  s <- numeric(k)

  nonzero <- denominator != 0
  s[nonzero] <- numerator[nonzero] / denominator[nonzero]

  s
}

#' @param traits `[matrix]` TODO num_nodes by num_traits
#' @param U `[matrix]` left singular vectors from svd of ARD data num_nodes by num_traits
#' @param Y `[matrix]` left singular vectors from svd of ARD data num_nodes by num_traits
estimate_spectrum_naive_mp <- function(U, traits, Y) {
  s <- crossprod(U, Y) %*% MASS::ginv(crossprod(U, traits))
  diag(s)
}

# essentially estimate_spectrum_ard, but rotationally invariant
estimate_spectrum_geig <- function(U, traits, Y) {
  N <- as.matrix(crossprod(U, Y) %*% crossprod(traits, U))
  D <- crossprod(U, traits) %*% crossprod(traits, U)
  geigen(N, D)$values
}

#' @title Get Spectrum via Pseudo-Inverse (PI) Estimator
#'
#' @description Implements the rotationally-invariant "plug-in" estimator
#' based on the Moore-Penrose pseudo-inverse.
#'
#' This function is computationally efficient and suitable for large networks.
#' It avoids forming the n x n matrix P_hat by using a matrix-free
#' approach with RSpectra::eigs_sym.
#'
#' @param Y The n x p Aggregated Relational Data (ARD) matrix.
#' @param W The n x p trait matrix.
#' @param k The number of latent dimensions (rank of P).
#'
#' @return A numeric vector of the k estimated eigenvalues.
#' @export
#'
#' @examples
#' # See the runnable example at the end of this script.
estimate_spectrum_pseudo <- function(U, traits, Y) {
  M <- crossprod(U, Y) %*% MASS::ginv(traits) %*% U
  svd(M)$d
}
