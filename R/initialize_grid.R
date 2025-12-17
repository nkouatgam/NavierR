#' Initialize the simulation grid for Navier-Stokes
#'
#' @description Creates a 2D grid and initializes velocity, pressure, and parameters
#' for Navier-Stokes simulation.
#'
#' @param nx Number of grid points in x-direction.
#' @param ny Number of grid points in y-direction.
#' @param rho Fluid density.
#' @param nu Kinematic viscosity.
#' @param dt Time step.
#' @param nt Number of time iterations.
#'
#' @return A list containing simulation parameters and matrices (u, v, p, b).
#' @export
initialize_grid <- function(nx = 41, ny = 41,
                            rho = 1, nu = 0.1,
                            dt = 0.001, nt = 500) {

  grid <- list(
    nx = nx, ny = ny,
    dx = 2/(nx-1), dy = 2/(ny-1),
    rho = rho, nu = nu,
    dt = dt, nt = nt,
    u = matrix(0, nx, ny),
    v = matrix(0, nx, ny),
    p = matrix(0, nx, ny),
    b = matrix(0, nx, ny)
  )

  return(grid)
}
