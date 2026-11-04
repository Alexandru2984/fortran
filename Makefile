FC = gfortran
CC = gcc
CFLAGS = -O3 -Wall -Wextra -fstack-protector-strong -D_FORTIFY_SOURCE=2 -fPIE -Wformat -Wformat-security -Werror=format-security -pthread
FFLAGS = -O3 -Wall -Wextra -fstack-protector-strong -fPIE

.PHONY: all test clean

all: build/fortran_server

build/fortran_server: build/sim.o build/fortran_server.o
	$(CC) $(CFLAGS) -o build/fortran_server build/sim.o build/fortran_server.o -lgfortran -lm -pie -Wl,-z,relro,-z,now

build/sim.o: src/sim.f90
	@mkdir -p build logs
	$(FC) $(FFLAGS) -c src/sim.f90 -o build/sim.o -J build/

build/fortran_server.o: api/server.c
	@mkdir -p build logs
	$(CC) $(CFLAGS) -c api/server.c -o build/fortran_server.o

build/test_fortran_physics: build/sim.o tests/test_fortran_physics.f90
	$(FC) $(FFLAGS) tests/test_fortran_physics.f90 build/sim.o -o build/test_fortran_physics -I build/ -pie -Wl,-z,relro,-z,now

test: all build/test_fortran_physics
	./build/test_fortran_physics
	chmod +x scripts/test_api.sh
	./scripts/test_api.sh

clean:
	rm -rf build/* logs/port.info
