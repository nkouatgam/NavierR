#' Visualize velocity field using arrows
#'
#' @description Creates a quiver plot of the velocity field using ggplot2.
#'
#' @param grid A grid resulting from \code{simulate_navier_stokes()}.
#'
#' @return A ggplot2 object.
#' @export
#' @import ggplot2
visualize <- function(grid) {
  df <- expand.grid(
    x = 1:grid$nx,
    y = 1:grid$ny
  )

  df$u <- as.vector(grid$u)
  df$v <- as.vector(grid$v)

  gg <- ggplot(df, aes(x, y)) +
    geom_segment(aes(xend = x + u, yend = y + v),
                 arrow = arrow(length = unit(0.1, "cm"))) +
    coord_fixed() +
    ggtitle("Velocity field (Navier–Stokes)") +
    theme_minimal()

  return(gg)
}
