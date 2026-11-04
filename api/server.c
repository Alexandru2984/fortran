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
#define NCELLS (NX * NY)
#define DEFAULT_PORT 8080
#define MAX_ACTIVE_CLIENTS 16
#define THREAD_STACK_SIZE (512 * 1024)
#define REQ_BUFFER_SIZE 4096

/* Fortran 2008/2018 iso_c_binding entry points (src/sim.f90) */
extern void sim_init_preset(int preset_id);
extern void sim_step_n(int n_steps);
extern void sim_interact_ext(int cx, int cy, int brush_type, int radius, double val);
extern void sim_set_params(double solar, double coriolis, double co2, double diffusion);
extern void sim_set_astronomy(double declination, int diurnal_flag);
extern void sim_export_snapshot(
    double *sh, double *su, double *sv, double *st, double *sq,
    double *sz, double *srain, double *sice, double *saero, double *svort,
    char *meta_json, int meta_cap, int *meta_len);
extern void sim_telemetry_json(char *out_json, int max_len, int *actual_len);
extern void sim_probe_json(int px, int py, char *out_json, int max_len, int *actual_len);
extern void sim_cross_section_json(int lat_y, char *out_json, int max_len, int *actual_len);
extern void sim_trajectory_json(int x1, int y1, int x2, int y2, char *out_json, int max_len, int *actual_len);
extern void sim_ensemble_json(char *out_json, int max_len, int *actual_len);
extern void sim_snapshot_json(int op_code, int slot_id, char *out_json, int max_len, int *actual_len);
extern void sim_sounding_json(int px, int py, char *out_json, int max_len, int *actual_len);
extern void sim_spectrum_json(char *out_json, int max_len, int *actual_len);
extern void sim_stations_json(char *out_json, int max_len, int *actual_len);
extern void sim_dynamics_json(char *out_json, int max_len, int *actual_len);
extern void sim_renewables_json(char *out_json, int max_len, int *actual_len);
extern void sim_ocean_json(int op_code, char *out_json, int max_len, int *actual_len);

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

static int append_grid_array(char *buf, size_t cap, size_t *off, const char *name, const double *arr) {
    if (append_fmt(buf, cap, off, "\"%s\":[", name) < 0) return -1;
    for (int i = 0; i < NCELLS; i++) {
        if (append_fmt(buf, cap, off, "%.2f%s", SAFE(arr[i]), (i == NCELLS - 1) ? "" : ",") < 0) {
            return -1;
        }
    }
    if (append_fmt(buf, cap, off, "]") < 0) return -1;
    return 0;
}

static void send_response(int client_fd, const char* status, const char* content_type, const char* body, size_t len) {
    char header[1024];
    int hlen = snprintf(header, sizeof(header),
        "HTTP/1.1 %s\r\n"
        "Content-Type: %s; charset=utf-8\r\n"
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

static void send_full_state_response(int client_fd, int advance_steps) {
    double *fields = malloc(sizeof(double) * NCELLS * 10);
    char *meta_buf = malloc(16384);
    if (!fields || !meta_buf) {
        free(fields);
        free(meta_buf);
        const char *err = "{\"error\":\"memory\"}";
        send_response(client_fd, "500 Internal Server Error", "application/json", err, strlen(err));
        return;
    }

    double *sh    = fields + NCELLS * 0;
    double *su    = fields + NCELLS * 1;
    double *sv    = fields + NCELLS * 2;
    double *st    = fields + NCELLS * 3;
    double *sq    = fields + NCELLS * 4;
    double *sz    = fields + NCELLS * 5;
    double *srain = fields + NCELLS * 6;
    double *sice  = fields + NCELLS * 7;
    double *saero = fields + NCELLS * 8;
    double *svort = fields + NCELLS * 9;
    int meta_len = 0;

    pthread_mutex_lock(&grid_mutex);
    if (advance_steps > 0) {
        sim_step_n(advance_steps);
    }
    sim_export_snapshot(sh, su, sv, st, sq, sz, srain, sice, saero, svort, meta_buf, 16384, &meta_len);
    pthread_mutex_unlock(&grid_mutex);

    size_t alloc_size = 2400000;
    char *json = malloc(alloc_size);
    if (!json) {
        free(fields);
        free(meta_buf);
        const char *err = "{\"error\":\"memory\"}";
        send_response(client_fd, "500 Internal Server Error", "application/json", err, strlen(err));
        return;
    }

    size_t off = 0;
    int ok = 0;
    if (append_fmt(json, alloc_size, &off, "{\"nx\":%d,\"ny\":%d,\"meta\":%s,", NX, NY, meta_buf) < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "h", sh) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, ",") < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "u", su) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, ",") < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "v", sv) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, ",") < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "t", st) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, ",") < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "q", sq) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, ",") < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "z", sz) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, ",") < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "rain", srain) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, ",") < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "ice", sice) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, ",") < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "aero", saero) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, ",") < 0) ok = -1;
    if (ok == 0 && append_grid_array(json, alloc_size, &off, "vort", svort) < 0) ok = -1;
    if (ok == 0 && append_fmt(json, alloc_size, &off, "}") < 0) ok = -1;

    if (ok == 0) {
        send_response(client_fd, "200 OK", "application/json", json, off);
    } else {
        const char *err = "{\"error\":\"serialization\"}";
        send_response(client_fd, "500 Internal Server Error", "application/json", err, strlen(err));
    }

    free(json);
    free(meta_buf);
    free(fields);
}

static void handle_request(int client_fd, char* request) {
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

    char *query = strchr(target, '?');
    if (query) {
        *query = '\0';
        query++;
    } else {
        query = "";
    }

    if (strcmp(target, "/api/status") == 0) {
        char meta[8192];
        int meta_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_telemetry_json(meta, (int)sizeof(meta), &meta_len);
        pthread_mutex_unlock(&grid_mutex);

        char resp[9000];
        int rlen = snprintf(resp, sizeof(resp), "{\"status\":\"ok\",\"engine\":\"Fortran 2018 Multi-Physics NWP\",\"telemetry\":%s}", meta);
        if (rlen > 0 && (size_t)rlen < sizeof(resp)) {
            send_response(client_fd, "200 OK", "application/json", resp, (size_t)rlen);
        }
    } else if (strcmp(target, "/api/state") == 0) {
        send_full_state_response(client_fd, 0);
    } else if (strcmp(target, "/api/simulate") == 0) {
        int steps = parse_query_int(query, "steps", 1, 1, 20);
        send_full_state_response(client_fd, steps);
    } else if (strcmp(target, "/api/reset") == 0 || strcmp(target, "/api/preset") == 0) {
        int preset_id = parse_query_int(query, "id", 0, 0, 8);
        if (preset_id == 0) preset_id = parse_query_int(query, "preset", 1, 1, 8);
        pthread_mutex_lock(&grid_mutex);
        sim_init_preset(preset_id);
        pthread_mutex_unlock(&grid_mutex);

        char resp[128];
        int rlen = snprintf(resp, sizeof(resp), "{\"status\":\"reset\",\"preset\":%d}", preset_id);
        send_response(client_fd, "200 OK", "application/json", resp, (size_t)rlen);
    } else if (strcmp(target, "/api/interact") == 0) {
        int cx = parse_query_int(query, "x", NX / 2, 0, NX - 1) + 1;
        int cy = parse_query_int(query, "y", NY / 2, 0, NY - 1) + 1;
        int btype = parse_query_int(query, "btype", 1, 1, 7);
        int radius = parse_query_int(query, "radius", 8, 2, 30);
        double val = parse_query_double(query, "val", 1.0, -25.0, 25.0);

        pthread_mutex_lock(&grid_mutex);
        sim_interact_ext(cx, cy, btype, radius, val);
        pthread_mutex_unlock(&grid_mutex);
        const char* msg = "{\"status\":\"interacted\"}";
        send_response(client_fd, "200 OK", "application/json", msg, strlen(msg));
    } else if (strcmp(target, "/api/params") == 0) {
        double solar = parse_query_double(query, "solar", 1.0, 0.5, 1.6);
        double coriolis = parse_query_double(query, "coriolis", 1.0, 0.0, 2.5);
        double co2 = parse_query_double(query, "co2", 1.0, 0.5, 2.5);
        double diffusion = parse_query_double(query, "diffusion", 1.0, 0.2, 2.0);
        double decl = parse_query_double(query, "declination", 999.0, -23.5, 23.5);
        int diurnal = parse_query_int(query, "diurnal", -1, 0, 1);

        char meta[8192];
        int meta_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_set_params(solar, coriolis, co2, diffusion);
        if (decl <= 23.5 && diurnal >= 0) {
            sim_set_astronomy(decl, diurnal);
        }
        sim_telemetry_json(meta, (int)sizeof(meta), &meta_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", meta, (size_t)meta_len);
    } else if (strcmp(target, "/api/probe") == 0) {
        int px = parse_query_int(query, "x", NX / 2, 0, NX - 1);
        int py = parse_query_int(query, "y", NY / 2, 0, NY - 1);

        char probe_json[4096];
        int probe_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_probe_json(px, py, probe_json, (int)sizeof(probe_json), &probe_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", probe_json, (size_t)probe_len);
    } else if (strcmp(target, "/api/cross_section") == 0) {
        int lat_y = parse_query_int(query, "y", NY / 2, 0, NY - 1);
        char cs_json[8192];
        int cs_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_cross_section_json(lat_y, cs_json, (int)sizeof(cs_json), &cs_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", cs_json, (size_t)cs_len);
    } else if (strcmp(target, "/api/trajectory") == 0) {
        int x1 = parse_query_int(query, "x1", 20, 0, NX - 1);
        int y1 = parse_query_int(query, "y1", 40, 0, NY - 1);
        int x2 = parse_query_int(query, "x2", 80, 0, NX - 1);
        int y2 = parse_query_int(query, "y2", 35, 0, NY - 1);
        char tr_json[8192];
        int tr_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_trajectory_json(x1, y1, x2, y2, tr_json, (int)sizeof(tr_json), &tr_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", tr_json, (size_t)tr_len);
    } else if (strcmp(target, "/api/ensemble") == 0) {
        char ens_json[4096];
        int ens_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_ensemble_json(ens_json, (int)sizeof(ens_json), &ens_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", ens_json, (size_t)ens_len);
    } else if (strcmp(target, "/api/snapshot") == 0) {
        int op = parse_query_int(query, "op", 3, 1, 3);
        int slot = parse_query_int(query, "slot", 1, 1, 4);
        char snap_json[4096];
        int snap_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_snapshot_json(op, slot, snap_json, (int)sizeof(snap_json), &snap_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", snap_json, (size_t)snap_len);
    } else if (strcmp(target, "/api/sounding") == 0) {
        int px = parse_query_int(query, "x", NX / 2, 0, NX - 1);
        int py = parse_query_int(query, "y", NY / 2, 0, NY - 1);
        char snd_json[8192];
        int snd_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_sounding_json(px, py, snd_json, (int)sizeof(snd_json), &snd_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", snd_json, (size_t)snd_len);
    } else if (strcmp(target, "/api/spectrum") == 0) {
        char spec_json[8192];
        int spec_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_spectrum_json(spec_json, (int)sizeof(spec_json), &spec_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", spec_json, (size_t)spec_len);
    } else if (strcmp(target, "/api/stations") == 0) {
        char stn_json[8192];
        int stn_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_stations_json(stn_json, (int)sizeof(stn_json), &stn_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", stn_json, (size_t)stn_len);
    } else if (strcmp(target, "/api/dynamics") == 0) {
        char dyn_json[8192];
        int dyn_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_dynamics_json(dyn_json, (int)sizeof(dyn_json), &dyn_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", dyn_json, (size_t)dyn_len);
    } else if (strcmp(target, "/api/renewables") == 0) {
        char ren_json[4096];
        int ren_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_renewables_json(ren_json, (int)sizeof(ren_json), &ren_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", ren_json, (size_t)ren_len);
    } else if (strcmp(target, "/api/ocean") == 0) {
        int op = parse_query_int(query, "op", 0, 0, 5);
        char ocn_json[4096];
        int ocn_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_ocean_json(op, ocn_json, (int)sizeof(ocn_json), &ocn_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", ocn_json, (size_t)ocn_len);
    } else if (strcmp(target, "/api/telemetry") == 0) {
        char meta[8192];
        int meta_len = 0;
        pthread_mutex_lock(&grid_mutex);
        sim_telemetry_json(meta, (int)sizeof(meta), &meta_len);
        pthread_mutex_unlock(&grid_mutex);

        send_response(client_fd, "200 OK", "application/json", meta, (size_t)meta_len);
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
    sim_init_preset(1);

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
