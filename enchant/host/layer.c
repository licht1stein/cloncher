#define _GNU_SOURCE
#include <errno.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>
#include "../../native/layer-protocol.h"
#include "content.h"

// One connection and one keyboard-focused surface per invocation. We never
// reuse a submitted buffer until the compositor has released it.
static struct wl_display *display;
static struct wl_compositor *compositor;
static struct wl_shm *shm;
static struct wl_proxy *shell;
static struct wl_surface *surface;
static struct wl_keyboard *keyboard;
static bool configured, dirty = true, benchmark;
static int status = -1, width = 640, height;

struct frame {
    struct wl_buffer *buffer;
    uint32_t *pixels;
    bool busy;
};
static struct frame frames[2];

static void released(void *data, struct wl_buffer *buffer) {
    ((struct frame *)data)->busy = false;
}
static const struct wl_buffer_listener release_listener = {released};

static bool allocate(struct frame *f) {
    int size = width * height * 4;
    int fd = memfd_create("cloncher-ec", MFD_CLOEXEC);
    if (fd < 0 || ftruncate(fd, size)) return false;
    f->pixels = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (f->pixels == MAP_FAILED) return false;
    struct wl_shm_pool *pool = wl_shm_create_pool(shm, fd, size);
    close(fd);
    if (!pool) return false;
    f->buffer = wl_shm_pool_create_buffer(pool, 0, width, height, width * 4, WL_SHM_FORMAT_ARGB8888);
    wl_shm_pool_destroy(pool);
    return f->buffer && wl_buffer_add_listener(f->buffer, &release_listener, f) == 0;
}

static void submit(void) {
    struct frame *f = frames[0].busy ? &frames[1] : &frames[0];
    if (f->busy) return;
    if (!f->buffer && !allocate(f)) { status = 2; return; }
    content_draw(f->pixels, width, height);
    wl_surface_attach(surface, f->buffer, 0, 0);
    wl_surface_damage(surface, 0, 0, width, height);
    wl_surface_commit(surface);
    f->busy = true;
    dirty = false;
    if (wl_display_flush(display) < 0) { status = 2; return; }
    if (benchmark) {
        struct timespec now;
        clock_gettime(CLOCK_MONOTONIC, &now);
        printf("%lld", (long long)now.tv_sec * 1000000000 + now.tv_nsec);
        status = 0;
    }
}

static void configure(void *data, struct wl_proxy *role, uint32_t serial, uint32_t w, uint32_t h) {
    wl_proxy_marshal_flags(role, ACK_CONFIGURE, NULL, 1, 0, serial);
    configured = dirty = true;
}
static void closed(void *data, struct wl_proxy *role) { status = 1; }
static const struct {
    void (*configure)(void *, struct wl_proxy *, uint32_t, uint32_t, uint32_t);
    void (*closed)(void *, struct wl_proxy *);
} layer_events = {configure, closed};

static void keymap(void *data, struct wl_keyboard *kb, uint32_t fmt, int fd, uint32_t size) {
    if (fmt == WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1) content_keymap(fd, size);
    else { close(fd); status = 2; }
}
static void enter(void *data, struct wl_keyboard *kb, uint32_t serial, struct wl_surface *s, struct wl_array *keys) {}
static void leave(void *data, struct wl_keyboard *kb, uint32_t serial, struct wl_surface *s) {
    if (status < 0) status = 1;
}
static void key(void *data, struct wl_keyboard *kb, uint32_t serial, uint32_t t, uint32_t code, uint32_t state) {
    if (status >= 0 || state != WL_KEYBOARD_KEY_STATE_PRESSED) return;
    int result = content_key(code);
    if (result) status = result < 0 ? 1 : 0;
    dirty = true;
}
static void modifiers(void *data, struct wl_keyboard *kb, uint32_t serial, uint32_t depressed,
                      uint32_t latched, uint32_t locked, uint32_t group) {
    content_modifiers(depressed, latched, locked, group);
}
static const struct wl_keyboard_listener keys = {
    .keymap = keymap, .enter = enter, .leave = leave, .key = key, .modifiers = modifiers
};
static void capabilities(void *data, struct wl_seat *seat, uint32_t caps) {
    if (!keyboard && (caps & WL_SEAT_CAPABILITY_KEYBOARD)) {
        keyboard = wl_seat_get_keyboard(seat);
        wl_keyboard_add_listener(keyboard, &keys, NULL);
    }
}
static const struct wl_seat_listener seat_events = {.capabilities = capabilities};
static void global(void *data, struct wl_registry *r, uint32_t id, const char *name, uint32_t version) {
    if (!strcmp(name, "wl_compositor")) compositor = wl_registry_bind(r, id, &wl_compositor_interface, 1);
    else if (!strcmp(name, "wl_shm")) shm = wl_registry_bind(r, id, &wl_shm_interface, 1);
    else if (!strcmp(name, shell_interface.name)) shell = wl_registry_bind(r, id, &shell_interface, 1);
    else if (!benchmark && !strcmp(name, "wl_seat")) {
        struct wl_seat *seat = wl_registry_bind(r, id, &wl_seat_interface, 1);
        wl_seat_add_listener(seat, &seat_events, NULL);
    }
}
static void removed(void *data, struct wl_registry *registry, uint32_t id) {}
static const struct wl_registry_listener globals = {global, removed};

int main(int argc, char **argv) {
    if (argc < 2 || argc > 5) return 2;
    benchmark = argc == 5 && !strcmp(argv[4], "--benchmark");
    display = wl_display_connect(NULL);
    if (!display) return 2;
    struct wl_registry *registry = wl_display_get_registry(display);
    wl_registry_add_listener(registry, &globals, NULL);
    wl_display_flush(display);
    FILE *input = argc >= 4 ? fopen(argv[3], "r") : stdin;
    if (!input) return 2;
    content_init(argv[1], argc >= 3 ? atoi(argv[2]) : -1, input);
    fclose(input);
    height = content_height();
    if (height <= 0 || height > 4096 || wl_display_roundtrip(display) < 0 || !compositor || !shell || !shm) return 2;
    surface = wl_compositor_create_surface(compositor);
    struct wl_proxy *role = wl_proxy_marshal_flags(shell, 0, &layer_surface_interface, 1, 0,
                                                   NULL, surface, NULL, LAYER_OVERLAY, "cloncher-ec");
    if (!role) return 2;
    wl_proxy_add_listener(role, (void (**)(void))&layer_events, NULL);
    wl_proxy_marshal_flags(role, SET_SIZE, NULL, 1, 0, (uint32_t)width, (uint32_t)height);
    wl_proxy_marshal_flags(role, SET_KEYBOARD_INTERACTIVITY, NULL, 1, 0,
                           benchmark ? KEYBOARD_NONE : KEYBOARD_EXCLUSIVE);
    if (benchmark) {
        struct wl_region *empty = wl_compositor_create_region(compositor);
        wl_surface_set_input_region(surface, empty);
        wl_region_destroy(empty);
    }
    wl_surface_commit(surface);
    while (status < 0) {
        if (wl_display_dispatch(display) < 0) return 2;
        if (configured && dirty && status < 0) submit();
    }
    wl_display_disconnect(display);
    return status;
}
