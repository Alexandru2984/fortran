#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <sys/socket.h>
#include <netinet/in.h>
#include <arpa/inet.h>
#include <math.h>
#include <pthread.h>

#define SAFE(v) (isfinite(v) ? (v) : 0.0)

#define NX 100
#define NY 100
#define PORT 8080

extern void init_grid(double* h, double* u, double* v, double* t, double* q, double* z, int nx, int ny);
extern void step_grid(const double* h, const double* u, const double* v, 
                      const double* t, const double* q, const double* z, 
                      double* h_nxt, double* u_nxt, double* v_nxt, 
                      double* t_nxt, double* q_nxt, int nx, int ny);
extern void interact(double* h, double* u, double* v, double* t, double* q, double* z, 
                     int nx, int ny, int cx, int cy, int brush_type, double val);

double h[NX * NY], u[NX * NY], v[NX * NY], t_temp[NX * NY], q_moist[NX * NY], z_terr[NX * NY];
double h_nxt[NX * NY], u_nxt[NX * NY], v_nxt[NX * NY], t_nxt[NX * NY], q_nxt[NX * NY];

/* Guards the grid arrays above: one client thread per connection now,
   so concurrent /api/simulate, /api/reset and /api/interact calls would
   otherwise read and mutate the same buffers at once. */
static pthread_mutex_t grid_mutex = PTHREAD_MUTEX_INITIALIZER;

void send_response(int client_fd, const char* status, const char* content_type, const char* body, size_t len) {
    char header[1024];
    snprintf(header, sizeof(header), 
        "HTTP/1.1 %s\r\n"
        "Content-Type: %s\r\n"
        "Access-Control-Allow-Origin: *\r\n"
        "Content-Length: %zu\r\n"
        "Connection: close\r\n\r\n", 
        status, content_type, len);
    if (write(client_fd, header, strlen(header)) < 0) return;
    if (write(client_fd, body, len) < 0) return;
}

void handle_request(int client_fd, char* request) {
    if (strncmp(request, "GET /api/status", 15) == 0) {
        const char* msg = "{\"status\":\"ok\"}";
        send_response(client_fd, "200 OK", "application/json", msg, strlen(msg));
    } else if (strncmp(request, "GET /api/simulate", 17) == 0) {
        pthread_mutex_lock(&grid_mutex);
        step_grid(h, u, v, t_temp, q_moist, z_terr, h_nxt, u_nxt, v_nxt, t_nxt, q_nxt, NX, NY);
        memcpy(h, h_nxt, sizeof(h));
        memcpy(u, u_nxt, sizeof(u));
        memcpy(v, v_nxt, sizeof(v));
        memcpy(t_temp, t_nxt, sizeof(t_temp));
        memcpy(q_moist, q_nxt, sizeof(q_moist));

        // Allocate 1.5MB for JSON building to be absolutely safe
        size_t alloc_size = 1500000;
        char* json = malloc(alloc_size);
        if(!json) {
            pthread_mutex_unlock(&grid_mutex);
            const char* err = "{\"error\":\"memory\"}";
            send_response(client_fd, "500 Internal Server Error", "application/json", err, strlen(err));
            return;
        }

        char* ptr = json;
        ptr += sprintf(ptr, "{\"nx\":%d,\"ny\":%d,\"h\":[", NX, NY);
        for(int i=0; i<NX*NY; i++) ptr += sprintf(ptr, "%.2f%s", SAFE(h[i]), (i==NX*NY-1)?"":",");
        ptr += sprintf(ptr, "],\"u\":[");
        for(int i=0; i<NX*NY; i++) ptr += sprintf(ptr, "%.2f%s", SAFE(u[i]), (i==NX*NY-1)?"":",");
        ptr += sprintf(ptr, "],\"v\":[");
        for(int i=0; i<NX*NY; i++) ptr += sprintf(ptr, "%.2f%s", SAFE(v[i]), (i==NX*NY-1)?"":",");
        ptr += sprintf(ptr, "],\"t\":[");
        for(int i=0; i<NX*NY; i++) ptr += sprintf(ptr, "%.2f%s", SAFE(t_temp[i]), (i==NX*NY-1)?"":",");
        ptr += sprintf(ptr, "],\"q\":[");
        for(int i=0; i<NX*NY; i++) ptr += sprintf(ptr, "%.2f%s", SAFE(q_moist[i]), (i==NX*NY-1)?"":",");
        ptr += sprintf(ptr, "],\"z\":[");
        for(int i=0; i<NX*NY; i++) ptr += sprintf(ptr, "%.2f%s", SAFE(z_terr[i]), (i==NX*NY-1)?"":",");
        sprintf(ptr, "]}");
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", json, strlen(json));
        free(json);
    } else if (strncmp(request, "GET /api/reset", 14) == 0) {
        pthread_mutex_lock(&grid_mutex);
        init_grid(h, u, v, t_temp, q_moist, z_terr, NX, NY);
        pthread_mutex_unlock(&grid_mutex);
        const char* msg = "{\"status\":\"reset\"}";
        send_response(client_fd, "200 OK", "application/json", msg, strlen(msg));
    } else if (strncmp(request, "GET /api/interact", 16) == 0) {
        int cx = NX/2, cy = NY/2, btype = 1;
        double val = 1.0;
        char* px = strstr(request, "x="); if (px) cx = atoi(px + 2);
        char* py = strstr(request, "y="); if (py) cy = atoi(py + 2);
        char* pt = strstr(request, "btype="); if (pt) btype = atoi(pt + 6);
        char* pv = strstr(request, "val="); if (pv) val = SAFE(atof(pv + 4));

        // Security bounds checking
        if (cx < 0) { cx = 0; }
        if (cx >= NX) { cx = NX - 1; }
        if (cy < 0) { cy = 0; }
        if (cy >= NY) { cy = NY - 1; }
        if (val < -1000.0) { val = -1000.0; }
        if (val > 1000.0) { val = 1000.0; }

        pthread_mutex_lock(&grid_mutex);
        interact(h, u, v, t_temp, q_moist, z_terr, NX, NY, cx, cy, btype, val);
        pthread_mutex_unlock(&grid_mutex);
        const char* msg = "{\"status\":\"interacted\"}";
        send_response(client_fd, "200 OK", "application/json", msg, strlen(msg));
    } else {
        const char* msg = "Not Found";
        send_response(client_fd, "404 Not Found", "text/plain", msg, strlen(msg));
    }
}

void* handle_connection(void *arg) {
    int client_fd = *(int*)arg;
    free(arg);

    struct timeval tv;
    tv.tv_sec = 3;
    tv.tv_usec = 0;
    setsockopt(client_fd, SOL_SOCKET, SO_RCVTIMEO, (const char*)&tv, sizeof tv);

    char buffer[1024] = {0};
    int bytes_read = read(client_fd, buffer, 1023);
    if (bytes_read > 0) {
        buffer[bytes_read] = '\0';
        handle_request(client_fd, buffer);
    }
    close(client_fd);
    return NULL;
}

int main(int argc, char *argv[]) {
    init_grid(h, u, v, t_temp, q_moist, z_terr, NX, NY);

    int server_fd;
    struct sockaddr_in address;
    int opt = 1;
    int addrlen = sizeof(address);
    int port = PORT;

    if ((server_fd = socket(AF_INET, SOCK_STREAM, 0)) == 0) {
        perror("socket failed"); exit(EXIT_FAILURE);
    }
    if (setsockopt(server_fd, SOL_SOCKET, SO_REUSEADDR, &opt, sizeof(opt))) {
        perror("setsockopt"); exit(EXIT_FAILURE);
    }

    address.sin_family = AF_INET;
    /* Bind to loopback by default: nginx is the only front door and ufw
       blocks the rest anyway. FORTRAN_BIND_ADDR overrides it for local
       test rigs that need to reach the port from another host. */
    const char *bind_addr = getenv("FORTRAN_BIND_ADDR");
    if (bind_addr == NULL) bind_addr = "127.0.0.1";
    if (inet_pton(AF_INET, bind_addr, &address.sin_addr) != 1) {
        fprintf(stderr, "invalid FORTRAN_BIND_ADDR=%s\n", bind_addr);
        exit(EXIT_FAILURE);
    }
    address.sin_port = htons(port);

    while (bind(server_fd, (struct sockaddr *)&address, sizeof(address)) < 0) {
        printf("Port %d occupied, trying next...\n", port);
        port++;
        address.sin_port = htons(port);
    }
    
    if (listen(server_fd, 128) < 0) {
        perror("listen"); exit(EXIT_FAILURE);
    }

    printf("Server listening on port %d\n", port);

    FILE *f = fopen("logs/port.info", "w");
    if(f) {
        fprintf(f, "%d\n", port);
        fclose(f);
    }

    while(1) {
        int client_fd = accept(server_fd, (struct sockaddr *)&address, (socklen_t*)&addrlen);
        if (client_fd < 0) continue;

        int *fd_arg = malloc(sizeof(int));
        if (!fd_arg) { close(client_fd); continue; }
        *fd_arg = client_fd;

        pthread_t tid;
        if (pthread_create(&tid, NULL, handle_connection, fd_arg) != 0) {
            close(client_fd);
            free(fd_arg);
            continue;
        }
        pthread_detach(tid);
    }
    return 0;
}