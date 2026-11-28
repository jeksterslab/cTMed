.DeltaCentral <- function(delta_t,
                          phi,
                          vcov_phi_vec,
                          type) {
  if (type == "total") {
    Fun <- .TotalCentralVec
  }
  if (type == "direct") {
    Fun <- .DirectCentralVec
  }
  if (type == "indirect") {
    Fun <- .IndirectCentralVec
  }
  constructor <- function(delta_t,
                          varnames) {
    function(x) {
      output <- Fun(
        phi_vec = x,
        delta_t = delta_t
      )
      names(x = output) <- varnames
      output
    }
  }
  func <- constructor(
    delta_t = delta_t,
    varnames = colnames(x = phi)
  )
  dim(x = phi) <- NULL
  jacobian <- numDeriv::jacobian(
    func = func,
    x = phi
  )
  list(
    delta_t = delta_t,
    jacobian = jacobian,
    est = func(x = phi),
    vcov = jacobian %*% vcov_phi_vec %*% t(x = jacobian)
  )
}
