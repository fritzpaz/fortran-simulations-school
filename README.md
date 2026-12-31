# Fortran Numerical & Monte Carlo Simulations

Six classic numerical methods and Monte Carlo simulations written in Fortran (originally built for CMS 495 Numerical Methods at Rollins College), organized with a reproducible `Makefile`, C-ABI/WASM Euler kernel, and `gfortran` CI.

## Simulations

| Directory | Program | Description |
|---|---|---|
| `simulations/exoplanet-transit/` | `exoplanet_transit.for` | Models five exoplanets of different radii transiting a uniformly bright M2 star, computing circle-overlap flux dips and writing per-planet light-curve CSVs (`transitP1.csv` to `transitP5.csv`). |
| `simulations/planetary-orbits/` | `planet_orbits.for` | Computes `(t, x, y)` orbital time series for planets Venus through Neptune over three full orbits using Kepler's third law (`T = a^(3/2)`). Co-authored with Christian Santiago. |
| `simulations/toothpicks-pi/` | `toothpicks_pi.f90` | Estimates pi via Monte Carlo toothpick drops (7 cm sticks on a 4x4 grid of 30 cm tiles) using `pi ≈ 28 * drops / (30 * crossings)`. |
| `simulations/euler-ode/` | `euler_ode.for`, `euler_kernel.f90` | Solves `y' + 2y = x^3 e^(-2x)`, `y(0) = 1` (exact solution `(1 + x^4/4) e^(-2x)`). Note: preserves the original forward-index update (`x = x + h` before evaluating `f(x, y)`), giving `0.800082` at `h = 0.1, n = 1` and `0.810046` at `h = 0.05, n = 2`. Includes a `bind(C)` Fortran 2003 kernel (`euler_kernel.f90`) suitable for WebAssembly/FFI compilation. |
| `simulations/blackjack/` | `blackjack.for` | Interactive 52-card Blackjack simulator with dynamic ace scoring and the classic five-card Charlie rule. |
| `simulations/midnight/` | `midnight.for` | Interactive two-player Midnight (1-4-24) six-dice strategy game. |

## Build and Run

Requires `gfortran` (GCC Fortran):

```bash
# Build all binaries and the C-ABI Euler kernel
make all

# Run any simulation
./build/exoplanet_transit
./build/planet_orbits
./build/toothpicks_pi
./build/euler_ode
./build/blackjack
./build/midnight

# Clean build artifacts
make clean
```

## Notes & Attribution

- Original course projects from Rollins College CMS 495 (Numerical Methods).
- `planetary-orbits` was co-authored by Fritz Stapfer Paz and Christian Santiago; planetary orbital parameters reference NASA NSSDC.
- Historical quirks from the original assignments (such as the forward-index Euler step and five-card Charlie check order in Blackjack) are intentionally preserved and documented.

## License

Apache License 2.0 (see [LICENSE](./LICENSE)) for Fritz Stapfer Paz's authored code; co-authored files retain original attribution above.
