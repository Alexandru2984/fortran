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

ENGINE  := kinds spectral shallow_water
TESTS   := dynamics

OBJ     := $(ENGINE:%=$(BUILD)/%.o)

.PHONY: all test clean
.SECONDARY:
all: $(OBJ)

$(BUILD)/%.o: src/engine/%.f90 | $(BUILD)
	$(FC) $(STD) $(FFLAGS) $(EXTRA) -J $(BUILD) -c $< -o $@

$(BUILD)/spectral.o $(BUILD)/shallow_water.o: EXTRA := $(FAST)
$(BUILD)/spectral.o: $(BUILD)/kinds.o
$(BUILD)/shallow_water.o: $(BUILD)/spectral.o

$(BUILD)/test_%: tests/test_%.f90 $(OBJ)
	$(FC) $(STD) $(FFLAGS) -I $(BUILD) -J $(BUILD) $< $(OBJ) -o $@ $(LDFLAGS)

test: $(TESTS:%=$(BUILD)/test_%)
	@set -e; for t in $^; do ./$$t; done

$(BUILD):
	mkdir -p $@

clean:
	rm -rf $(BUILD)
