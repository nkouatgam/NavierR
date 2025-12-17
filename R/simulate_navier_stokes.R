#' Run full Navier-Stokes simulation
#'
#' @description Iteratively computes RHS, pressure, and velocity for
#' a complete Navier-Stokes simulation.
#'
#' @param grid A grid initialized with \code{initialize_grid()}.
#'
#' @return Final grid state containing velocity and pressure fields.
#' @export
simulate_navier_stokes <- function(grid) {
  for (n in 1:grid$nt) {
    grid <- build_rhs(grid)
    grid <- solve_pressure(grid)
    grid <- update_velocity(grid)
  }
  return(grid)
}
