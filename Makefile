FC = gfortran
CC = gcc
CFLAGS = -O3 -Wall -fstack-protector-strong -D_FORTIFY_SOURCE=2 -fPIE -Wformat -Wformat-security -Werror=format-security -pthread
FFLAGS = -O3 -Wall -fstack-protector-strong -fPIE

all: build/fortran_server

build/fortran_server: build/sim.o build/fortran_server.o
	$(CC) $(CFLAGS) -o build/fortran_server build/sim.o build/fortran_server.o -lgfortran -lm -pie -Wl,-z,relro,-z,now

build/sim.o: src/sim.f90
	@mkdir -p build
	$(FC) $(FFLAGS) -c src/sim.f90 -o build/sim.o -J build/

build/fortran_server.o: api/server.c
	@mkdir -p build
	$(CC) $(CFLAGS) -c api/server.c -o build/fortran_server.o

clean:
	rm -rf build/* logs/port.info
