#' Build RHS for Poisson pressure equation
#'
#' @description Computes the right-hand side term of the pressure Poisson equation
#' used in the Navier-Stokes solver.
#'
#' @param grid A grid object produced by \code{initialize_grid()}.
#'
#' @return Updated grid list including matrix \code{b}.
#' @export
build_rhs <- function(grid) {
  u <- grid$u; v <- grid$v
  dx <- grid$dx; dy <- grid$dy
  rho <- grid$rho; dt <- grid$dt

  b <- matrix(0, grid$nx, grid$ny)

  for (i in 2:(grid$nx-1)) {
    for (j in 2:(grid$ny-1)) {
      b[i,j] <- rho * (
        (1/dt) *
          ((u[i+1,j] - u[i-1,j])/(2*dx) +
             (v[i,j+1] - v[i,j-1])/(2*dy)) -
          ((u[i+1,j] - u[i-1,j])/(2*dx))^2 -
          2 * (
            (u[i,j+1] - u[i,j-1])/(2*dy) *
              (v[i+1,j] - v[i-1,j])/(2*dx)
          ) -
          ((v[i,j+1] - v[i,j-1])/(2*dy))^2
      )
    }
  }

  grid$b <- b
  return(grid)
}
