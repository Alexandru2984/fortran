FC      ?= gfortran
ifeq ($(origin FC),default)
FC      := gfortran
endif
MARCH   ?= x86-64-v3
BUILD   ?= build
FFLAGS  ?= -O3 -march=$(MARCH)
# -frecursive keeps every local on the stack, which the threaded server relies on.
STD     := -std=f2018 -frecursive -fopenmp -fPIE -Wall -Wextra -Wno-compare-reals \
           -fstack-protector-strong -Werror=trampolines
LDFLAGS += -pie -Wl,-z,relro,-z,now,-z,noexecstack
# Lets the compiler vectorise reductions in the transforms; NaN semantics are kept.
FAST    := -fno-signed-zeros -fno-trapping-math -fassociative-math -funroll-loops

MODEL   := kinds spectral shallow_water geography_data planet scenarios
ENGINE  := $(MODEL) coast_data contours analysis missions textbuf raster imagefile chart bulletin
SERVER  := posix http static names postcards frames service api
obj      = $(1:%=$(BUILD)/%.o)
LIBRARY := data/scenarios.bin
JOBS    ?= 6

vpath %.f90 src/engine src/server

.PHONY: all run levels test test-dynamics test-planet test-missions test-units test-http test-site clean
.SECONDARY:
all: $(BUILD)/fortran_server $(BUILD)/render $(LIBRARY)

$(BUILD)/%.o: %.f90 | $(BUILD)
	$(FC) $(STD) $(FFLAGS) $(EXTRA) -J $(BUILD) -c $< -o $@

$(BUILD)/spectral.o $(BUILD)/shallow_water.o: EXTRA := $(FAST)
$(call obj,spectral textbuf raster http static): $(BUILD)/kinds.o
$(BUILD)/static.o: $(BUILD)/textbuf.o
$(BUILD)/shallow_water.o $(BUILD)/contours.o: $(BUILD)/spectral.o
$(BUILD)/planet.o: $(call obj,shallow_water geography_data)
$(BUILD)/scenarios.o: $(BUILD)/planet.o
$(BUILD)/analysis.o: $(call obj,planet contours)
$(BUILD)/missions.o: $(call obj,scenarios analysis)
$(BUILD)/imagefile.o: $(BUILD)/raster.o
$(BUILD)/chart.o: $(call obj,scenarios analysis raster coast_data)
$(BUILD)/bulletin.o: $(call obj,analysis textbuf)
$(BUILD)/postcards.o: $(call obj,scenarios analysis textbuf posix)
$(BUILD)/frames.o: $(call obj,chart missions textbuf names)
$(BUILD)/service.o: $(call obj,frames postcards bulletin imagefile posix)
$(BUILD)/api.o: $(call obj,service http static)

$(BUILD)/spinup: src/tools/spinup.f90 $(call obj,$(MODEL))
	$(FC) $(STD) $(FFLAGS) -I $(BUILD) $^ -o $@ $(LDFLAGS)

$(BUILD)/render: src/tools/render.f90 $(call obj,$(ENGINE))
	$(FC) $(STD) $(FFLAGS) -I $(BUILD) $^ -o $@ $(LDFLAGS)

$(BUILD)/fortran_server: src/server/main.f90 $(call obj,$(ENGINE) $(SERVER))
	$(FC) $(STD) $(FFLAGS) -I $(BUILD) $^ -o $@ $(LDFLAGS)

# Climates settle over months of model time; this is done once per change of the model.
$(LIBRARY): $(BUILD)/spinup
	@mkdir -p $(@D)
	OMP_NUM_THREADS=$(JOBS) $(BUILD)/spinup $@

# The starting points of the missions are kept in the repository. Remake them by hand when
# the model changes, then check with test-missions that the missions still work.
levels: $(BUILD)/levels $(LIBRARY)
	$(BUILD)/levels $(LIBRARY) data/missions.bin

$(BUILD)/levels: src/tools/levels.f90 $(call obj,$(MODEL) coast_data contours analysis missions)
	$(FC) $(STD) $(FFLAGS) -I $(BUILD) $^ -o $@ $(LDFLAGS)

$(BUILD)/test_%: tests/test_%.f90 $(call obj,$(ENGINE) $(SERVER))
	$(FC) $(STD) $(FFLAGS) -I $(BUILD) $^ -o $@ $(LDFLAGS)

# Serves the site and the API on http://127.0.0.1:8080 without any other software.
run: all
	FORTRAN_STATIC=frontend $(BUILD)/fortran_server

test: test-units test-dynamics test-planet test-missions test-http test-site

test-units test-dynamics: test-%: $(BUILD)/test_%
	$<

test-planet: $(BUILD)/test_planet $(LIBRARY)
	OMP_NUM_THREADS=4 $< $(LIBRARY)

test-missions: $(BUILD)/test_missions $(LIBRARY)
	OMP_NUM_THREADS=1 $< $(LIBRARY)

test-http: all
	python3 tests/test_http.py

test-site:
	python3 tests/test_site.py

$(BUILD):
	mkdir -p $@

clean:
	rm -rf $(BUILD) data/scenarios.bin
