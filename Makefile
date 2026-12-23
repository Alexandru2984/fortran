FC      ?= gfortran
MARCH   ?= x86-64-v3
BUILD   ?= build
FFLAGS  ?= -O3 -march=$(MARCH)
# -frecursive keeps every local on the stack, which the threaded server relies on.
STD     := -std=f2018 -frecursive -fopenmp -fPIE -Wall -Wextra -Wno-compare-reals \
           -fstack-protector-strong
LDFLAGS += -pie -Wl,-z,relro,-z,now
# Lets the compiler vectorise reductions in the transforms; NaN semantics are kept.
FAST    := -fno-signed-zeros -fno-trapping-math -fassociative-math -funroll-loops

ENGINE  := kinds spectral shallow_water geography_data planet scenarios contours analysis textbuf
OBJ     := $(ENGINE:%=$(BUILD)/%.o)
LIBRARY := data/scenarios.bin
JOBS    ?= 6

.PHONY: all test test-dynamics test-planet clean
.SECONDARY:
all: $(OBJ) $(LIBRARY)

$(BUILD)/%.o: src/engine/%.f90 | $(BUILD)
	$(FC) $(STD) $(FFLAGS) $(EXTRA) -J $(BUILD) -c $< -o $@

$(BUILD)/spectral.o $(BUILD)/shallow_water.o: EXTRA := $(FAST)
$(BUILD)/spectral.o $(BUILD)/textbuf.o: $(BUILD)/kinds.o
$(BUILD)/shallow_water.o: $(BUILD)/spectral.o
$(BUILD)/planet.o: $(BUILD)/shallow_water.o $(BUILD)/geography_data.o
$(BUILD)/scenarios.o: $(BUILD)/planet.o
$(BUILD)/contours.o: $(BUILD)/spectral.o
$(BUILD)/analysis.o: $(BUILD)/planet.o $(BUILD)/contours.o

$(BUILD)/spinup: src/tools/spinup.f90 $(BUILD)/scenarios.o
	$(FC) $(STD) $(FFLAGS) -I $(BUILD) $< $(filter-out %/contours.o %/analysis.o %/textbuf.o,$(OBJ)) -o $@ $(LDFLAGS)

# Climates settle over months of model time; this is done once per change of the model.
$(LIBRARY): $(BUILD)/spinup
	@mkdir -p $(@D)
	OMP_NUM_THREADS=$(JOBS) $(BUILD)/spinup $@

$(BUILD)/test_%: tests/test_%.f90 $(OBJ)
	$(FC) $(STD) $(FFLAGS) -I $(BUILD) $< $(OBJ) -o $@ $(LDFLAGS)

test: test-dynamics test-planet

test-dynamics: $(BUILD)/test_dynamics
	$<

test-planet: $(BUILD)/test_planet $(LIBRARY)
	OMP_NUM_THREADS=4 $< $(LIBRARY)

$(BUILD):
	mkdir -p $@

clean:
	rm -rf $(BUILD) data/scenarios.bin
