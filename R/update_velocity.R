#' Update velocity fields using Navier-Stokes equations
#'
#' @description Computes the new velocity fields (u, v) based on convection,
#' diffusion, and pressure gradients.
#'
#' @param grid A grid list from \code{solve_pressure()}.
#'
#' @return Updated grid containing new u and v matrices.
#' @export
update_velocity <- function(grid) {
  u <- grid$u; v <- grid$v; p <- grid$p
  dx <- grid$dx; dy <- grid$dy
  rho <- grid$rho; nu <- grid$nu; dt <- grid$dt

  un <- u; vn <- v

  for (i in 2:(grid$nx-1)) {
    for (j in 2:(grid$ny-1)) {

      u[i,j] <- un[i,j] -
        un[i,j]*dt/dx * (un[i,j] - un[i-1,j]) -
        vn[i,j]*dt/dy * (un[i,j] - un[i,j-1]) -
        dt/(2*rho*dx) * (p[i+1,j] - p[i-1,j]) +
        nu * dt * (
          (un[i+1,j] - 2*un[i,j] + un[i-1,j]) / dx^2 +
            (un[i,j+1] - 2*un[i,j] + un[i,j-1]) / dy^2
        )

      v[i,j] <- vn[i,j] -
        un[i,j]*dt/dx * (vn[i,j] - vn[i-1,j]) -
        vn[i,j]*dt/dy * (vn[i,j] - vn[i,j-1]) -
        dt/(2*rho*dy) * (p[i,j+1] - p[i,j-1]) +
        nu * dt * (
          (vn[i+1,j] - 2*vn[i,j] + vn[i-1,j]) / dx^2 +
            (vn[i,j+1] - 2*vn[i,j] + vn[i,j-1]) / dy^2
        )
    }
  }

  ## Boundary conditions
  u[1,] <- 0; u[grid$nx,] <- 0
  u[,1] <- 0; u[,grid$ny] <- 1  # moving lid
  v[1,] <- 0; v[grid$nx,] <- 0
  v[,1] <- 0; v[,grid$ny] <- 0

  grid$u <- u
  grid$v <- v

  return(grid)
}
