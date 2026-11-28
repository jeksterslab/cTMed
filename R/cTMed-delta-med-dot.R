.DeltaMed <- function(delta_t,
                      phi,
                      vcov_phi_vec,
                      from,
                      to,
                      med) {
  constructor <- function(delta_t,
                          from,
                          to,
                          med) {
    function(x) {
      .MedVec(
        phi_vec = x,
        delta_t = delta_t,
        from = from,
        to = to,
        med = med
      )
    }
  }
  func <- constructor(
    delta_t = delta_t,
    from = from,
    to = to,
    med = med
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
