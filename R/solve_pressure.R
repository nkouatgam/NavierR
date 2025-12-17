#' Solve pressure Poisson equation
#'
#' @description Iteratively solves the pressure field needed to enforce incompressibility.
#'
#' @param grid A grid object from \code{build_rhs()}.
#' @param nit Number of iterations for the Poisson solver.
#'
#' @return Updated grid with new pressure matrix \code{p}.
#' @export
solve_pressure <- function(grid, nit = 50) {
  p <- grid$p
  b <- grid$b
  dx <- grid$dx; dy <- grid$dy

  for (k in 1:nit) {
    pn <- p

    for (i in 2:(grid$nx-1)) {
      for (j in 2:(grid$ny-1)) {
        p[i,j] <- (
          (dy^2 * (pn[i+1,j] + pn[i-1,j]) +
             dx^2 * (pn[i,j+1] + pn[i,j-1])) /
            (2 * (dx^2 + dy^2)) -
            dx^2 * dy^2 /
            (2 * (dx^2 + dy^2)) * b[i,j]
        )
      }
    }

    ## boundary conditions
    p[,grid$ny] <- p[,grid$ny-1]
    p[,1]       <- p[,2]
    p[grid$nx,] <- p[grid$nx-1,]
    p[1,]       <- p[2,]
  }

  grid$p <- p
  return(grid)
}
