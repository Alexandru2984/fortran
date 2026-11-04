#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <errno.h>
#include <signal.h>
#include <sys/socket.h>
#include <sys/time.h>
#include <netinet/in.h>
#include <arpa/inet.h>
#include <math.h>
#include <pthread.h>
#include <stdarg.h>

#define SAFE(v) (isfinite(v) ? (v) : 0.0)

#define NX 100
#define NY 100
#define DEFAULT_PORT 8080
#define MAX_ACTIVE_CLIENTS 16
#define THREAD_STACK_SIZE (512 * 1024)
#define REQ_BUFFER_SIZE 4096

extern void init_grid(double* h, double* u, double* v, double* t, double* q, double* z, int nx, int ny);
extern void step_grid(const double* h, const double* u, const double* v,
                      const double* t, const double* q, const double* z,
                      double* h_nxt, double* u_nxt, double* v_nxt,
                      double* t_nxt, double* q_nxt, int nx, int ny);
extern void interact(double* h, double* u, double* v, double* t, double* q, double* z,
                     int nx, int ny, int cx, int cy, int brush_type, double val);

static double h[NX * NY], u[NX * NY], v[NX * NY], t_temp[NX * NY], q_moist[NX * NY], z_terr[NX * NY];
static double h_nxt[NX * NY], u_nxt[NX * NY], v_nxt[NX * NY], t_nxt[NX * NY], q_nxt[NX * NY];

static pthread_mutex_t grid_mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_mutex_t client_count_mutex = PTHREAD_MUTEX_INITIALIZER;
static int active_clients = 0;

static int write_all(int fd, const char *buf, size_t len) {
    size_t sent = 0;
    while (sent < len) {
        ssize_t n = send(fd, buf + sent, len - sent, MSG_NOSIGNAL);
        if (n < 0) {
            if (errno == EINTR) continue;
            return -1;
        }
        if (n == 0) return -1;
        sent += (size_t)n;
    }
    return 0;
}

static int append_fmt(char *buf, size_t cap, size_t *offset, const char *fmt, ...)
    __attribute__((format(printf, 4, 5)));

static int append_fmt(char *buf, size_t cap, size_t *offset, const char *fmt, ...) {
    if (*offset >= cap) return -1;
    va_list ap;
    va_start(ap, fmt);
    int n = vsnprintf(buf + *offset, cap - *offset, fmt, ap);
    va_end(ap);
    if (n < 0 || (size_t)n >= cap - *offset) {
        *offset = cap;
        return -1;
    }
    *offset += (size_t)n;
    return 0;
}

static void send_response(int client_fd, const char* status, const char* content_type, const char* body, size_t len) {
    char header[1024];
    int hlen = snprintf(header, sizeof(header),
        "HTTP/1.1 %s\r\n"
        "Content-Type: %s\r\n"
        "Content-Length: %zu\r\n"
        "Cache-Control: no-store, no-cache, must-revalidate\r\n"
        "X-Content-Type-Options: nosniff\r\n"
        "X-Frame-Options: DENY\r\n"
        "Referrer-Policy: strict-origin-when-cross-origin\r\n"
        "Connection: close\r\n\r\n",
        status, content_type, len);
    if (hlen < 0 || (size_t)hlen >= sizeof(header)) return;
    if (write_all(client_fd, header, (size_t)hlen) < 0) return;
    if (len > 0 && body != NULL) {
        write_all(client_fd, body, len);
    }
}

/* Safely extract query parameter value from an isolated query string */
static const char* find_query_param(const char* query, const char* key, size_t key_len) {
    if (!query || !*query) return NULL;
    const char *p = query;
    while (*p) {
        if (strncmp(p, key, key_len) == 0 && p[key_len] == '=') {
            return p + key_len + 1;
        }
        const char *amp = strchr(p, '&');
        if (!amp) break;
        p = amp + 1;
    }
    return NULL;
}

static int parse_query_int(const char* query, const char* key, int default_val, int min_val, int max_val) {
    const char *val_str = find_query_param(query, key, strlen(key));
    if (!val_str) return default_val;
    char *endptr = NULL;
    errno = 0;
    long v = strtol(val_str, &endptr, 10);
    if (errno != 0 || endptr == val_str) return default_val;
    if (v < min_val) return min_val;
    if (v > max_val) return max_val;
    return (int)v;
}

static double parse_query_double(const char* query, const char* key, double default_val, double min_val, double max_val) {
    const char *val_str = find_query_param(query, key, strlen(key));
    if (!val_str) return default_val;
    char *endptr = NULL;
    errno = 0;
    double v = strtod(val_str, &endptr);
    if (errno != 0 || endptr == val_str || !isfinite(v)) return default_val;
    if (v < min_val) return min_val;
    if (v > max_val) return max_val;
    return v;
}

/* Verify browser requests are not cross-site (Sec-Fetch-Site: cross-site blocked) */
static int is_cross_site_request(const char *raw_headers) {
    const char *sec = strstr(raw_headers, "Sec-Fetch-Site:");
    if (!sec) sec = strstr(raw_headers, "sec-fetch-site:");
    if (sec) {
        sec += 15;
        while (*sec == ' ' || *sec == '\t') sec++;
        if (strncmp(sec, "cross-site", 10) == 0) return 1;
    }
    return 0;
}

static int serialize_grid_json(
    const double *sh, const double *su, const double *sv,
    const double *st, const double *sq, const double *sz,
    char **out_buf, size_t *out_len)
{
    size_t alloc_size = 1500000;
    char *json = malloc(alloc_size);
    if (!json) return -1;

    size_t off = 0;
    if (append_fmt(json, alloc_size, &off, "{\"nx\":%d,\"ny\":%d,\"h\":[", NX, NY) < 0) goto fail;
    for (int i = 0; i < NX * NY; i++) {
        if (append_fmt(json, alloc_size, &off, "%.2f%s", SAFE(sh[i]), (i == NX * NY - 1) ? "" : ",") < 0) goto fail;
    }
    if (append_fmt(json, alloc_size, &off, "],\"u\":[") < 0) goto fail;
    for (int i = 0; i < NX * NY; i++) {
        if (append_fmt(json, alloc_size, &off, "%.2f%s", SAFE(su[i]), (i == NX * NY - 1) ? "" : ",") < 0) goto fail;
    }
    if (append_fmt(json, alloc_size, &off, "],\"v\":[") < 0) goto fail;
    for (int i = 0; i < NX * NY; i++) {
        if (append_fmt(json, alloc_size, &off, "%.2f%s", SAFE(sv[i]), (i == NX * NY - 1) ? "" : ",") < 0) goto fail;
    }
    if (append_fmt(json, alloc_size, &off, "],\"t\":[") < 0) goto fail;
    for (int i = 0; i < NX * NY; i++) {
        if (append_fmt(json, alloc_size, &off, "%.2f%s", SAFE(st[i]), (i == NX * NY - 1) ? "" : ",") < 0) goto fail;
    }
    if (append_fmt(json, alloc_size, &off, "],\"q\":[") < 0) goto fail;
    for (int i = 0; i < NX * NY; i++) {
        if (append_fmt(json, alloc_size, &off, "%.2f%s", SAFE(sq[i]), (i == NX * NY - 1) ? "" : ",") < 0) goto fail;
    }
    if (append_fmt(json, alloc_size, &off, "],\"z\":[") < 0) goto fail;
    for (int i = 0; i < NX * NY; i++) {
        if (append_fmt(json, alloc_size, &off, "%.2f%s", SAFE(sz[i]), (i == NX * NY - 1) ? "" : ",") < 0) goto fail;
    }
    if (append_fmt(json, alloc_size, &off, "]}") < 0) goto fail;

    *out_buf = json;
    *out_len = off;
    return 0;

fail:
    free(json);
    return -1;
}

static void handle_request(int client_fd, char* request) {
    /* Extract first line (request line) */
    char *line_end = strstr(request, "\r\n");
    if (!line_end) line_end = strchr(request, '\n');
    const char *headers_start = line_end ? (line_end + 1) : "";

    char method[16] = {0};
    char target[512] = {0};
    if (sscanf(request, "%15s %511s", method, target) != 2) {
        const char* msg = "{\"error\":\"bad_request\"}";
        send_response(client_fd, "400 Bad Request", "application/json", msg, strlen(msg));
        return;
    }

    int is_get = (strcmp(method, "GET") == 0);
    int is_post = (strcmp(method, "POST") == 0);
    if (!is_get && !is_post) {
        const char* msg = "{\"error\":\"method_not_allowed\"}";
        send_response(client_fd, "405 Method Not Allowed", "application/json", msg, strlen(msg));
        return;
    }

    if (is_cross_site_request(headers_start)) {
        const char* msg = "{\"error\":\"forbidden_cross_site\"}";
        send_response(client_fd, "403 Forbidden", "application/json", msg, strlen(msg));
        return;
    }

    /* Split path and query string cleanly */
    char *query = strchr(target, '?');
    if (query) {
        *query = '\0';
        query++;
    } else {
        query = "";
    }

    if (strcmp(target, "/api/status") == 0) {
        const char* msg = "{\"status\":\"ok\"}";
        send_response(client_fd, "200 OK", "application/json", msg, strlen(msg));
    } else if (strcmp(target, "/api/simulate") == 0) {
        int steps = parse_query_int(query, "steps", 1, 1, 10);
        double *sh = malloc(sizeof(double) * NX * NY * 6);
        if (!sh) {
            const char* err = "{\"error\":\"memory\"}";
            send_response(client_fd, "500 Internal Server Error", "application/json", err, strlen(err));
            return;
        }
        double *su = sh + (NX * NY);
        double *sv = su + (NX * NY);
        double *st = sv + (NX * NY);
        double *sq = st + (NX * NY);
        double *sz = sq + (NX * NY);

        pthread_mutex_lock(&grid_mutex);
        for (int s = 0; s < steps; s++) {
            step_grid(h, u, v, t_temp, q_moist, z_terr, h_nxt, u_nxt, v_nxt, t_nxt, q_nxt, NX, NY);
            memcpy(h, h_nxt, sizeof(h));
            memcpy(u, u_nxt, sizeof(u));
            memcpy(v, v_nxt, sizeof(v));
            memcpy(t_temp, t_nxt, sizeof(t_temp));
            memcpy(q_moist, q_nxt, sizeof(q_moist));
        }
        memcpy(sh, h, sizeof(h));
        memcpy(su, u, sizeof(u));
        memcpy(sv, v, sizeof(v));
        memcpy(st, t_temp, sizeof(t_temp));
        memcpy(sq, q_moist, sizeof(q_moist));
        memcpy(sz, z_terr, sizeof(z_terr));
        pthread_mutex_unlock(&grid_mutex);

        char *json = NULL;
        size_t json_len = 0;
        if (serialize_grid_json(sh, su, sv, st, sq, sz, &json, &json_len) == 0) {
            send_response(client_fd, "200 OK", "application/json", json, json_len);
            free(json);
        } else {
            const char* err = "{\"error\":\"serialization\"}";
            send_response(client_fd, "500 Internal Server Error", "application/json", err, strlen(err));
        }
        free(sh);
    } else if (strcmp(target, "/api/reset") == 0) {
        pthread_mutex_lock(&grid_mutex);
        init_grid(h, u, v, t_temp, q_moist, z_terr, NX, NY);
        pthread_mutex_unlock(&grid_mutex);
        const char* msg = "{\"status\":\"reset\"}";
        send_response(client_fd, "200 OK", "application/json", msg, strlen(msg));
    } else if (strcmp(target, "/api/interact") == 0) {
        /* Note: Fortran uses 1-based indexing (1..NX, 1..NY) */
        int cx = parse_query_int(query, "x", NX / 2, 0, NX - 1) + 1;
        int cy = parse_query_int(query, "y", NY / 2, 0, NY - 1) + 1;
        int btype = parse_query_int(query, "btype", 1, 1, 10);
        double val = parse_query_double(query, "val", 1.0, -50.0, 50.0);

        pthread_mutex_lock(&grid_mutex);
        interact(h, u, v, t_temp, q_moist, z_terr, NX, NY, cx, cy, btype, val);
        pthread_mutex_unlock(&grid_mutex);
        const char* msg = "{\"status\":\"interacted\"}";
        send_response(client_fd, "200 OK", "application/json", msg, strlen(msg));
    } else {
        const char* msg = "{\"error\":\"not_found\"}";
        send_response(client_fd, "404 Not Found", "application/json", msg, strlen(msg));
    }
}

static void* handle_connection(void *arg) {
    int client_fd = *(int*)arg;
    free(arg);

    struct timeval tv;
    tv.tv_sec = 3;
    tv.tv_usec = 0;
    setsockopt(client_fd, SOL_SOCKET, SO_RCVTIMEO, (const char*)&tv, sizeof(tv));
    setsockopt(client_fd, SOL_SOCKET, SO_SNDTIMEO, (const char*)&tv, sizeof(tv));

    char buffer[REQ_BUFFER_SIZE];
    ssize_t bytes_read = recv(client_fd, buffer, sizeof(buffer) - 1, 0);
    if (bytes_read > 0) {
        buffer[bytes_read] = '\0';
        handle_request(client_fd, buffer);
    }
    close(client_fd);

    pthread_mutex_lock(&client_count_mutex);
    active_clients--;
    pthread_mutex_unlock(&client_count_mutex);
    return NULL;
}

int main(void) {
    signal(SIGPIPE, SIG_IGN);
    init_grid(h, u, v, t_temp, q_moist, z_terr, NX, NY);

    int server_fd;
    struct sockaddr_in address;
    int opt = 1;
    socklen_t addrlen = sizeof(address);
    int port = DEFAULT_PORT;

    const char *port_env = getenv("FORTRAN_PORT");
    if (port_env != NULL) {
        char *endptr = NULL;
        long p = strtol(port_env, &endptr, 10);
        if (endptr != port_env && p >= 1024 && p <= 65535) {
            port = (int)p;
        }
    }

    if ((server_fd = socket(AF_INET, SOCK_STREAM, 0)) < 0) {
        perror("socket failed");
        exit(EXIT_FAILURE);
    }
    if (setsockopt(server_fd, SOL_SOCKET, SO_REUSEADDR, &opt, sizeof(opt)) < 0) {
        perror("setsockopt");
        exit(EXIT_FAILURE);
    }

    memset(&address, 0, sizeof(address));
    address.sin_family = AF_INET;
    const char *bind_addr = getenv("FORTRAN_BIND_ADDR");
    if (bind_addr == NULL) bind_addr = "127.0.0.1";
    if (inet_pton(AF_INET, bind_addr, &address.sin_addr) != 1) {
        fprintf(stderr, "invalid FORTRAN_BIND_ADDR=%s\n", bind_addr);
        exit(EXIT_FAILURE);
    }
    address.sin_port = htons((uint16_t)port);

    if (bind(server_fd, (struct sockaddr *)&address, sizeof(address)) < 0) {
        perror("bind failed");
        exit(EXIT_FAILURE);
    }

    if (listen(server_fd, 128) < 0) {
        perror("listen");
        exit(EXIT_FAILURE);
    }

    printf("Fortran simulation server listening on %s:%d\n", bind_addr, port);
    fflush(stdout);

    FILE *f = fopen("logs/port.info", "w");
    if (f) {
        fprintf(f, "%d\n", port);
        fclose(f);
    }

    pthread_attr_t attr;
    pthread_attr_init(&attr);
    pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
    pthread_attr_setstacksize(&attr, THREAD_STACK_SIZE);

    while (1) {
        int client_fd = accept(server_fd, (struct sockaddr *)&address, &addrlen);
        if (client_fd < 0) {
            if (errno == EINTR) continue;
            continue;
        }

        pthread_mutex_lock(&client_count_mutex);
        if (active_clients >= MAX_ACTIVE_CLIENTS) {
            pthread_mutex_unlock(&client_count_mutex);
            const char *busy = "{\"error\":\"server_busy\"}";
            send_response(client_fd, "503 Service Unavailable", "application/json", busy, strlen(busy));
            close(client_fd);
            continue;
        }
        active_clients++;
        pthread_mutex_unlock(&client_count_mutex);

        int *fd_arg = malloc(sizeof(int));
        if (!fd_arg) {
            pthread_mutex_lock(&client_count_mutex);
            active_clients--;
            pthread_mutex_unlock(&client_count_mutex);
            close(client_fd);
            continue;
        }
        *fd_arg = client_fd;

        pthread_t tid;
        if (pthread_create(&tid, &attr, handle_connection, fd_arg) != 0) {
            pthread_mutex_lock(&client_count_mutex);
            active_clients--;
            pthread_mutex_unlock(&client_count_mutex);
            close(client_fd);
            free(fd_arg);
            continue;
        }
    }
    return 0;
}
