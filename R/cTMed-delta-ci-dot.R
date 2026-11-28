.DeltaCI <- function(object,
                     alpha = c(0.05, 0.01, 0.001)) {
  lapply(
    X = object$output,
    FUN = function(i) {
      ci <- .CIWald(
        est = i$est,
        se = sqrt(
          x = diag(
            x = i$vcov
          )
        ),
        theta = 0,
        alpha = alpha,
        z = TRUE,
        test = FALSE
      )
      ci <- cbind(
        interval = i$delta_t,
        ci
      )
      if (object$args$network) {
        rownames(x = ci) <- colnames(
          x = object$args$phi
        )
      } else {
        if (object$fun == "DeltaMed" || object$fun == "DeltaMedStd") {
          rownames(x = ci) <- c(
            "total",
            "direct",
            "indirect"
          )
        }
        if (object$fun == "DeltaBeta" || object$fun == "DeltaBetaStd") {
          varnames <- colnames(
            x = object$args$phi
          )
          x <- expand.grid(
            to = varnames,
            from = varnames
          )
          rownames(x = ci) <- sapply(
            X = seq_len(length.out = dim(x = x)[1]),
            FUN = function(i) {
              paste0("from ", x[i, 2], " to ", x[i, 1])
            }
          )
        }
      }
      ci
    }
  )
}
