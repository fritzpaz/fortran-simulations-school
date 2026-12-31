FC ?= gfortran
FIXED_FLAGS := -O2 -ffixed-form -ffixed-line-length-none -J build
FREE_FLAGS := -O2 -ffree-form -J build

BINARIES := \
	build/exoplanet_transit \
	build/planet_orbits \
	build/toothpicks_pi \
	build/euler_ode \
	build/blackjack \
	build/midnight

.PHONY: all clean

all: $(BINARIES) build/euler_kernel.o

build:
	mkdir -p build

build/exoplanet_transit: simulations/exoplanet-transit/exoplanet_transit.for | build
	$(FC) $(FIXED_FLAGS) $< -o $@

build/planet_orbits: simulations/planetary-orbits/planet_orbits.for | build
	$(FC) $(FIXED_FLAGS) $< -o $@

build/toothpicks_pi: simulations/toothpicks-pi/toothpicks_pi.f90 | build
	$(FC) $(FIXED_FLAGS) $< -o $@

build/euler_ode: simulations/euler-ode/euler_ode.for | build
	$(FC) $(FIXED_FLAGS) $< -o $@

build/euler_kernel.o: simulations/euler-ode/euler_kernel.f90 | build
	$(FC) $(FREE_FLAGS) -c $< -o $@

build/blackjack: simulations/blackjack/blackjack.for | build
	$(FC) $(FIXED_FLAGS) $< -o $@

build/midnight: simulations/midnight/midnight.for | build
	$(FC) $(FIXED_FLAGS) $< -o $@

clean:
	rm -rf build *.mod *.csv
