#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <sys/socket.h>
#include <netinet/in.h>
#include <arpa/inet.h>

#define NX 50
#define NY 50
#define PORT 8080

extern void init_grid(double* grid, int nx, int ny);
extern void step_grid(const double* grid, double* next_grid, int nx, int ny, double diff_rate);

double grid[NX * NY];
double next_grid[NX * NY];

void send_response(int client_fd, const char* status, const char* content_type, const char* body) {
    char header[1024];
    snprintf(header, sizeof(header), 
        "HTTP/1.1 %s\r\n"
        "Content-Type: %s\r\n"
        "Access-Control-Allow-Origin: *\r\n"
        "Content-Length: %zu\r\n"
        "Connection: close\r\n\r\n", 
        status, content_type, strlen(body));
    write(client_fd, header, strlen(header));
    write(client_fd, body, strlen(body));
}

void handle_request(int client_fd, char* request) {
    if (strncmp(request, "GET /api/status", 15) == 0) {
        send_response(client_fd, "200 OK", "application/json", "{\"status\":\"ok\"}");
    } else if (strncmp(request, "GET /api/simulate", 17) == 0) {
        step_grid(grid, next_grid, NX, NY, 0.2);
        memcpy(grid, next_grid, sizeof(grid));
        
        char* json = malloc(NX * NY * 32 + 1024);
        char* ptr = json;
        ptr += sprintf(ptr, "{\"grid\":[");
        for (int i=0; i<NX*NY; i++) {
            ptr += sprintf(ptr, "%.2f%s", grid[i], (i == NX*NY-1) ? "" : ",");
        }
        sprintf(ptr, "], \"nx\":%d, \"ny\":%d}", NX, NY);
        
        send_response(client_fd, "200 OK", "application/json", json);
        free(json);
    } else if (strncmp(request, "GET /api/reset", 14) == 0) {
        init_grid(grid, NX, NY);
        send_response(client_fd, "200 OK", "application/json", "{\"status\":\"reset\"}");
    } else {
        send_response(client_fd, "404 Not Found", "text/plain", "Not Found");
    }
}

int main(int argc, char *argv[]) {
    init_grid(grid, NX, NY);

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
    address.sin_addr.s_addr = INADDR_ANY;
    address.sin_port = htons(port);

    while (bind(server_fd, (struct sockaddr *)&address, sizeof(address)) < 0) {
        printf("Port %d occupied, trying next...\n", port);
        port++;
        address.sin_port = htons(port);
    }
    
    if (listen(server_fd, 10) < 0) {
        perror("listen"); exit(EXIT_FAILURE);
    }

    printf("Server listening on port %d\n", port);
    
    // Write port to a file so deployment scripts know where it bound
    FILE *f = fopen("logs/port.info", "w");
    if(f) {
        fprintf(f, "%d\n", port);
        fclose(f);
    }

    while(1) {
        int client_fd = accept(server_fd, (struct sockaddr *)&address, (socklen_t*)&addrlen);
        if (client_fd < 0) continue;
        
        char buffer[1024] = {0};
        read(client_fd, buffer, 1024);
        handle_request(client_fd, buffer);
        close(client_fd);
    }
    return 0;
}