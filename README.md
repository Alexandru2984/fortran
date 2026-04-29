# Fortran Weather Simulation Engine

## Project Overview
A web-based 2D environmental simulation engine. The core simulation is executed in Fortran for high performance, communicating via a lightweight C API to a modern HTML5 Canvas-based frontend.

## Architecture
- **Backend (Fortran):** Handles the mathematical modeling of heat diffusion using finite difference methods.
- **API (C):** A lightweight custom HTTP server written in C that links directly against the Fortran compiled code. It exposes REST endpoints (`/api/status`, `/api/simulate`, `/api/reset`).
- **Frontend (Vanilla JS + HTML5 Canvas):** A fast, responsive, and dark-themed UI that fetches grid states from the API and renders them smoothly.

## Build Instructions
1. Ensure you have `gfortran` and `gcc` installed.
2. Run `make` in the root directory:
   ```bash
   make
   ```
   This will compile the Fortran and C code into a single `build/server` binary.

## Run Instructions
1. Start the API server:
   ```bash
   ./build/server
   ```
   The server will attempt to bind to port 8080. If occupied, it will try the next available port and log the successful port to `logs/port.info`.

2. The frontend is fully static and located in the `frontend/` directory.

## Deployment Details
This application is designed to be served behind NGINX.
- **Domain:** fortran.micutu.com
- **Frontend:** NGINX serves `frontend/index.html` at `/`.
- **API Proxy:** NGINX proxies `/api/` to `http://127.0.0.1:8080`.

## Ports Used
- API Backend: 8080 (or next available port, see `logs/port.info`)
- NGINX: 80 / 443

## Troubleshooting
- **Port occupied:** The C server auto-increments the port if 8080 is in use.
- **Frontend not loading:** Check NGINX configuration and ensure the reverse proxy points to the correct port specified in `logs/port.info`.
- **CORS/Routing Issues:** Ensure all frontend API calls use the `/api/` prefix to correctly hit the NGINX proxy.
