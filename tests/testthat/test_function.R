### ==========================================================
### TEST SCRIPT FOR NAVIER–STOKES 2D FUNCTIONS
### ==========================================================

# --------------------------------------------------------------
# 1. Load or source your functions (VERY IMPORTANT)
# --------------------------------------------------------------
# If your functions are in a file called « navierR.R »
# source(« navierR.R »)

# If the functions are in your environment, you can skip this step


# --------------------------------------------------------------
# 2. Run a small simulation to test everything
# --------------------------------------------------------------

print(" Running test simulation…\n")

Result <- initialize_grid(
  Nx = 40,      # grid points in x
  Ny = 40,      # grid points in y
  Re = 100,     # Reynolds number
  Dt = 1e-4,    # time step
  Tmax = 0.01,  # total simulation time
  U = 1         # lid velocity
)

print(" Simulation completed.\n ")


# --------------------------------------------------------------
# 3. Extract the results
# --------------------------------------------------------------

Grid  <- result$grid        # grid info
Psi   <- result$psi         # streamfunction
Omega <- result$omega       # vorticity
U     <- result$u           # velocity u
V     <- result$v           # velocity v

print(" Fields extracted successfully.\n ")


# --------------------------------------------------------------
# 4. Basic checks of the solution
# --------------------------------------------------------------

print(" \n=== BASIC CHECKS ===\n ")
print(" Max velocity u : « , max(u), « \n ")
print(" Max velocity v : « , max(v), « \n ")
print(" Max vorticity : « , max(omega), « \n ")
print("Min vorticity : « , min(omega), « \n ")


# --------------------------------------------------------------
# 5. Quick visualizations
# --------------------------------------------------------------

# Streamfunction (psi)
Image(psi, main= "Streamfunction (psi) ", col=heat.colors(50))

# Vorticity (omega)
Image(omega, main= "Vorticity (omega) ", col=topo.colors(50))

# Velocity magnitude plot
Vel_mag <- sqrt(u^2 + v^2)
Image(vel_mag, main= "Velocity Magnitude ", col=terrain.colors(50))

print("\nBasic plots generated.\n ")


# --------------------------------------------------------------
# 6. Optional : quiver plot (requires NavierR package)
# --------------------------------------------------------------

if(require(NavierR)){
  print(" Generating quiver plot…\n ")
  Fields ::quiver(grid$x, grid$y, u, v,
                  Scale = 1,
                  Main = " Velocity Field (u, v) ")
} else {
  print(" Package ‘NavierR’ not installed. Skipping quiver plot.\n ")
}

print(" \n=== TEST COMPLETED ===\n ")
