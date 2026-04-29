FC = gfortran
CC = gcc
CFLAGS = -O3 -Wall
FFLAGS = -O3 -Wall

all: build/server

build/server: build/sim.o build/server.o
	$(CC) $(CFLAGS) -o build/server build/sim.o build/server.o -lgfortran

build/sim.o: src/sim.f90
	@mkdir -p build
	$(FC) $(FFLAGS) -c src/sim.f90 -o build/sim.o -J build/

build/server.o: api/server.c
	@mkdir -p build
	$(CC) $(CFLAGS) -c api/server.c -o build/server.o

clean:
	rm -rf build/* logs/port.info
