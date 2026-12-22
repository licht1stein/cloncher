#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <json-c/json.h>
#include <math.h>
#include <pango/pangocairo.h>
#include <cairo-ft.h>
#include <poll.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>
#include <xkbcommon/xkbcommon.h>
#include "../../native/layer-protocol.h"
#include "fractional-scale-v1.h"
#include "viewporter.h"

static bool benchmark, configured, focused, cancelled, failed, waiting, enter_queued;
static const char *png;
static struct wl_display *display;
static struct wl_compositor *compositor;
static struct wl_shm *shm;
static struct wl_proxy *shell, *role;
static struct wl_surface *surface;
static struct wp_viewporter *viewporter;
static struct wp_viewport *viewport;
static struct wp_fractional_scale_manager_v1 *scale_manager;
static struct wp_fractional_scale_v1 *fraction;
static int scale120 = 120;
static bool fractional, redraw;
static struct wl_seat *seat;
static uint32_t seat_id;
static struct wl_keyboard *keyboard;
static struct wl_pointer *pointer;
static int canvas_w, canvas_h, panel_x, panel_y, panel_w, panel_h;
static int mouse_x, mouse_y;
static bool hovering;
static struct xkb_state *state;
static GQueue events = G_QUEUE_INIT;
// Defaults for seats older than wl_keyboard.repeat_info (version 4).
static int repeat_rate = 25, repeat_delay = 400;
static uint32_t repeat_code;
static gint64 repeat_at;

static json_object *at(json_object *a, size_t i) {
    return json_object_array_get_idx(a, i);
}

static const char *str(json_object *a, size_t i) {
    json_object *v = at(a, i);
    return json_object_is_type(v, json_type_string) ? json_object_get_string(v) : "";
}

static bool color(cairo_t *cr, const char *s) {
    size_t n = strlen(s);
    if ((n != 7 && n != 9) || *s != '#' || strspn(s + 1, "0123456789abcdefABCDEF") != n - 1)
        return false;
    uint32_t c = strtoul(s + 1, NULL, 16);
    if (n == 7) c = (c << 8) | 255;
    cairo_set_source_rgba(cr, (c >> 24) / 255., ((c >> 16) & 255) / 255.,
                          ((c >> 8) & 255) / 255., (c & 255) / 255.);
    return true;
}

// Avoid a fontconfig search for simple menu text. Pango still handles
// shaping, missing glyphs, fallback fonts and ellipsizing.
static FT_Library ft;
static FT_Face face;
static cairo_font_face_t *font_face;
static bool simple_text(cairo_t *cr, double x, double y, double w, double size, const char *s) {
    if (!font_face) return false;
    for (const char *p = s; *p; p = g_utf8_next_char(p)) {
        gunichar c = g_utf8_get_char(p);
        if (!(g_unichar_isprint(c) && (c < 128 || c == 0x2026 || c == 0x276f ||
              c == 0x00b7 || c == 0x21b5 || g_unichar_type(c) == G_UNICODE_PRIVATE_USE))
            || !FT_Get_Char_Index(face, c)) return false;
    }
    cairo_set_font_face(cr, font_face);
    cairo_set_font_size(cr, size);
    cairo_text_extents_t ext;
    cairo_text_extents(cr, s, &ext);
    if (ext.x_advance > w) return false;
    cairo_font_extents_t metrics;
    cairo_font_extents(cr, &metrics);
    cairo_move_to(cr, x, y + metrics.ascent);
    cairo_show_text(cr, s);
    return true;
}

static bool draw(cairo_surface_t *image, json_object *commands) {
    cairo_t *cr = cairo_create(image);
    if (!png) {
        cairo_scale(cr, (double)cairo_image_surface_get_width(image) / canvas_w,
                    (double)cairo_image_surface_get_height(image) / canvas_h);
        cairo_translate(cr, panel_x, panel_y);
    }
    PangoLayout *layout = NULL;
    PangoFontDescription *font = NULL;
    bool ok = true;
    for (size_t i = 0; i < json_object_array_length(commands); i++) {
        json_object *cmd = at(commands, i);
        if (!json_object_is_type(cmd, json_type_array) || json_object_array_length(cmd) != 7) {
            ok = false;
            break;
        }
        double x = json_object_get_double(at(cmd, 1)), y = json_object_get_double(at(cmd, 2));
        double w = json_object_get_double(at(cmd, 3)), h = json_object_get_double(at(cmd, 4));
        if (!strcmp(str(cmd, 0), "box") && color(cr, str(cmd, 6))) {
            if (w <= 0 || h <= 0) continue;
            double r = CLAMP(json_object_get_double(at(cmd, 5)), 0, MIN(w, h) / 2);
            cairo_new_sub_path(cr);
            cairo_arc(cr, x+w-r, y+r, r, -M_PI_2, 0);
            cairo_arc(cr, x+w-r, y+h-r, r, 0, M_PI_2);
            cairo_arc(cr, x+r, y+h-r, r, M_PI_2, M_PI);
            cairo_arc(cr, x+r, y+r, r, M_PI, 3*M_PI_2);
            cairo_fill(cr);
        } else if (!strcmp(str(cmd, 0), "spinner") && color(cr, str(cmd, 6))) {
            double angle = (g_get_monotonic_time() % 900000) * (2 * M_PI / 900000.);
            cairo_save(cr);
            cairo_set_line_width(cr, h);
            cairo_set_line_cap(cr, CAIRO_LINE_CAP_ROUND);
            cairo_arc(cr, x, y, w, angle, angle + 1.45 * M_PI);
            cairo_stroke(cr);
            cairo_restore(cr);
        } else if (!strcmp(str(cmd, 0), "text") && color(cr, str(cmd, 5))) {
            if (w <= 0 || h <= 0) continue;
            if (simple_text(cr, x, y, w, h, str(cmd, 6))) continue;
            if (!layout) {
                layout = pango_cairo_create_layout(cr);
                font = pango_font_description_new();
                pango_font_description_set_family(font, "JetBrainsMono Nerd Font, JetBrains Mono, monospace");
                pango_layout_set_ellipsize(layout, PANGO_ELLIPSIZE_END);
                pango_layout_set_single_paragraph_mode(layout, TRUE);
            }
            pango_font_description_set_absolute_size(font, h * PANGO_SCALE);
            pango_layout_set_font_description(layout, font);
            pango_layout_set_width(layout, pango_units_from_double(w));
            pango_layout_set_text(layout, str(cmd, 6), -1);
            cairo_move_to(cr, x, y);
            pango_cairo_show_layout(cr, layout);
        } else {
            ok = false;
            break;
        }
    }
    if (layout) {
        pango_font_description_free(font);
        g_object_unref(layout);
    }
    ok = ok && cairo_status(cr) == CAIRO_STATUS_SUCCESS;
    cairo_destroy(cr);
    cairo_surface_flush(image);
    return ok;
}

static void released(void *data, struct wl_buffer *buffer) {
    wl_buffer_destroy(buffer);
}
static const struct wl_buffer_listener release_listener = {released};

// Each commit gets fresh storage. The compositor holds its own mapping until release.
static bool submit(json_object *frame) {
    int w = json_object_get_int(at(frame, 1)), h = json_object_get_int(at(frame, 2));
    json_object *commands = at(frame, 3);
    // Center the regular menu, not the combined menu and live actions.
    int extra = json_object_get_int(at(frame, 4));
    if (extra < 0 || extra > h) return false;
    if (png) {
        cairo_surface_t *image = cairo_image_surface_create(CAIRO_FORMAT_ARGB32, w, h);
        bool ok = draw(image, commands) && cairo_surface_write_to_png(image, png) == CAIRO_STATUS_SUCCESS;
        cairo_surface_destroy(image);
        return ok;
    }
    int old_w = panel_w, old_h = panel_h, old_y = panel_y;
    panel_w = w;
    panel_h = h;
    panel_x = (canvas_w - panel_w) / 2;
    panel_y = (canvas_h - (panel_h - extra)) / 2 - extra;
    if (extra && panel_h <= canvas_h) panel_y = MAX(0, panel_y);
    // Same mapping as surface.gpu.wayland/phys-dims and present-fb!:
    // round once at the buffer boundary. Input and scene stay logical.
    w = (canvas_w * scale120 + 60) / 120;
    h = (canvas_h * scale120 + 60) / 120;
    if ((uint64_t)w * h > 67108864) return false;
    if (viewport) wp_viewport_set_destination(viewport, canvas_w, canvas_h);
    else if (wl_surface_get_version(surface) >= 3)
        wl_surface_set_buffer_scale(surface, scale120 / 120);
    int size = w * h * 4;
    int fd = memfd_create("cloncher-display", MFD_CLOEXEC);
    if (fd < 0) return false;
    void *pixels = ftruncate(fd, size) ? MAP_FAILED :
        mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (pixels == MAP_FAILED) { close(fd); return false; }
    struct wl_shm_pool *pool = wl_shm_create_pool(shm, fd, size);
    close(fd);
    cairo_surface_t *image = cairo_image_surface_create_for_data(pixels, CAIRO_FORMAT_ARGB32, w, h, w * 4);
    bool ok = draw(image, commands);
    cairo_surface_destroy(image);
    munmap(pixels, size);
    if (!pool) return false;
    struct wl_buffer *buffer = ok ? wl_shm_pool_create_buffer(pool, 0, w, h, w * 4, WL_SHM_FORMAT_ARGB8888) : NULL;
    wl_shm_pool_destroy(pool);
    if (!buffer) return false;
    wl_buffer_add_listener(buffer, &release_listener, NULL);
    wl_surface_attach(surface, buffer, 0, 0);
    if (redraw || !old_w) {
        if (wl_surface_get_version(surface) >= 4) wl_surface_damage_buffer(surface, 0, 0, w, h);
        else wl_surface_damage(surface, 0, 0, canvas_w, canvas_h);
    } else {
        // The transparent margins haven't changed. Include the old panel
        // when results shrink, plus one logical pixel for fractional edges.
        int dw = MAX(old_w, panel_w), top = MIN(old_y, panel_y);
        int bottom = MAX(old_y + old_h, panel_y + panel_h);
        wl_surface_damage(surface, (canvas_w - dw) / 2 - 1, top - 1, dw + 2, bottom - top + 2);
    }
    wl_surface_commit(surface);
    redraw = false;
    return wl_display_flush(display) >= 0;
}

static void configure(void *data, struct wl_proxy *layer, uint32_t serial, uint32_t w, uint32_t h) {
    wl_proxy_marshal_flags(layer, ACK_CONFIGURE, NULL, 1, 0, serial);
    if (!w || !h || w > 16384 || h > 16384 || (uint64_t)w * h > 67108864) {
        failed = true;
        return;
    }
    if ((int)w != canvas_w || (int)h != canvas_h) redraw = true;
    canvas_w = w;
    canvas_h = h;
    configured = true;
}
static void closed(void *data, struct wl_proxy *layer) { cancelled = true; }
static const struct {
    void (*configure)(void *, struct wl_proxy *, uint32_t, uint32_t, uint32_t);
    void (*closed)(void *, struct wl_proxy *);
} layer_events = {configure, closed};

static void keymap(void *data, struct wl_keyboard *kb, uint32_t fmt, int fd, uint32_t size) {
    repeat_at = 0;
    void *map = mmap(NULL, size, PROT_READ, MAP_PRIVATE, fd, 0);
    close(fd);
    if (map == MAP_FAILED) { failed = true; return; }
    struct xkb_context *ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
    struct xkb_keymap *km = ctx && fmt == WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1 ?
        xkb_keymap_new_from_buffer(ctx, map, size - 1, XKB_KEYMAP_FORMAT_TEXT_V1, 0) : NULL;
    munmap(map, size);
    xkb_state_unref(state);
    state = km ? xkb_state_new(km) : NULL;
    xkb_keymap_unref(km);
    xkb_context_unref(ctx);
    if (!state) failed = true;
}
static void enter(void *data, struct wl_keyboard *kb, uint32_t serial, struct wl_surface *s, struct wl_array *keys) {
    focused = surface && s == surface;
}
static void leave(void *data, struct wl_keyboard *kb, uint32_t serial, struct wl_surface *s) {
    repeat_at = 0;
    if (surface && s == surface) cancelled = true;
}
static void repeat_info(void *data, struct wl_keyboard *kb, int32_t rate, int32_t delay) {
    repeat_rate = MAX(0, rate);
    repeat_delay = MAX(0, delay);
    repeat_at = 0;
}
static void queue_key(uint32_t code, bool repeated) {
    xkb_keysym_t sym = xkb_state_key_get_one_sym(state, code + 8);
    // Keep typeahead, but never queue a second activation or one during worker work.
    if (sym == XKB_KEY_Return || sym == XKB_KEY_KP_Enter) {
        if (repeated || !waiting || enter_queued || !g_queue_is_empty(&events)) return;
        enter_queued = true;
    }
    char name[128], text[8] = "";
    if (xkb_keysym_get_name(sym, name, sizeof name) <= 0) return;
    uint32_t cp = xkb_keysym_to_utf32(sym);
    if (cp && !g_unichar_iscntrl(cp)) xkb_keysym_to_utf8(sym, text, sizeof text);
    json_object *event = json_object_new_array();
    json_object_array_add(event, json_object_new_string(name));
    json_object_array_add(event, json_object_new_string(text));
    const char *mods[] = {XKB_MOD_NAME_CTRL, XKB_MOD_NAME_ALT, XKB_MOD_NAME_SHIFT};
    for (int i = 0; i < 3; i++)
        json_object_array_add(event, json_object_new_boolean(
            xkb_state_mod_name_is_active(state, mods[i], XKB_STATE_MODS_EFFECTIVE) > 0));
    json_object_array_add(event, json_object_new_boolean(repeated));
    g_queue_push_tail(&events, event);
}
static void key(void *data, struct wl_keyboard *kb, uint32_t serial, uint32_t t, uint32_t code, uint32_t action) {
    if (action == WL_KEYBOARD_KEY_STATE_RELEASED) {
        if (code == repeat_code) repeat_at = 0;
        return;
    }
    if (!focused || !state || action != WL_KEYBOARD_KEY_STATE_PRESSED) return;
    // Let XKB decide which physical keys repeat. Resolve the symbol and
    // modifiers again on each tick (e.g. Shift released while typing).
    if (xkb_keymap_key_repeats(xkb_state_get_keymap(state), code + 8)) {
        xkb_keysym_t sym = xkb_state_key_get_one_sym(state, code + 8);
        repeat_at = 0;
        if (repeat_rate && sym != XKB_KEY_Return && sym != XKB_KEY_KP_Enter &&
            sym != XKB_KEY_Escape) {
            repeat_code = code;
            repeat_at = g_get_monotonic_time() + (gint64)repeat_delay * 1000;
        }
    }
    queue_key(code, false);
}
static void modifiers(void *data, struct wl_keyboard *kb, uint32_t serial, uint32_t depressed,
                      uint32_t latched, uint32_t locked, uint32_t group) {
    if (state) xkb_state_update_mask(state, depressed, latched, locked, 0, 0, group);
}
static const struct wl_keyboard_listener keys = {
    .keymap = keymap, .enter = enter, .leave = leave, .key = key, .modifiers = modifiers,
    .repeat_info = repeat_info
};
static void motion(void *data, struct wl_pointer *p, uint32_t t, wl_fixed_t x, wl_fixed_t y) {
    mouse_x = wl_fixed_to_int(x);
    mouse_y = wl_fixed_to_int(y);
}
static void pointer_enter(void *data, struct wl_pointer *p, uint32_t serial,
                          struct wl_surface *s, wl_fixed_t x, wl_fixed_t y) {
    hovering = surface && surface == s;
    motion(data, p, 0, x, y);
}
static void pointer_leave(void *data, struct wl_pointer *p, uint32_t serial, struct wl_surface *s) {
    hovering = false;
}
static void button(void *data, struct wl_pointer *p, uint32_t serial, uint32_t t,
                   uint32_t code, uint32_t action) {
    if (!hovering || action != WL_POINTER_BUTTON_STATE_PRESSED) return;
    int x = mouse_x - panel_x, y = mouse_y - panel_y;
    if (x < 0 || y < 0 || x >= panel_w || y >= panel_h) {
        // Dismiss the whole session, not just the current submenu.
        cancelled = true;
    } else if (waiting && g_queue_is_empty(&events) && code == 0x110) {
        json_object *event = json_object_new_array();
        json_object_array_add(event, json_object_new_string("Click"));
        json_object_array_add(event, json_object_new_int(x));
        json_object_array_add(event, json_object_new_int(y));
        g_queue_push_tail(&events, event);
    }
}
static void move_selection(bool down) {
    json_object *event = json_object_new_array();
    json_object_array_add(event, json_object_new_string(down ? "Down" : "Up"));
    json_object_array_add(event, json_object_new_string(""));
    json_object_array_add(event, json_object_new_boolean(false));
    json_object_array_add(event, json_object_new_boolean(false));
    g_queue_push_tail(&events, event);
}
static void axis(void *data, struct wl_pointer *p, uint32_t t, uint32_t dir, wl_fixed_t value) {
    if (hovering && waiting && value && dir == WL_POINTER_AXIS_VERTICAL_SCROLL &&
        g_queue_is_empty(&events)) move_selection(value > 0);
}
static const struct wl_pointer_listener pointer_events = {
    .enter = pointer_enter, .leave = pointer_leave, .motion = motion, .button = button, .axis = axis
};
static void capabilities(void *data, struct wl_seat *s, uint32_t caps) {
    if (!(caps & WL_SEAT_CAPABILITY_KEYBOARD)) { cancelled = true; return; }
    if (!pointer && (caps & WL_SEAT_CAPABILITY_POINTER)) {
        pointer = wl_seat_get_pointer(s);
        wl_pointer_add_listener(pointer, &pointer_events, NULL);
    }
    if (!keyboard) {
        keyboard = wl_seat_get_keyboard(s);
        wl_keyboard_add_listener(keyboard, &keys, NULL);
    }
}
static void seat_name(void *data, struct wl_seat *s, const char *name) {}
static const struct wl_seat_listener seat_events = {.capabilities = capabilities, .name = seat_name};
static void set_scale(int scale) {
    if (scale >= 120 && scale <= 960 && scale != scale120) {
        scale120 = scale;
        redraw = true;
    }
}
static void preferred(void *data, struct wp_fractional_scale_v1 *obj, uint32_t scale) {
    fractional = true;
    set_scale(scale);
}
static const struct wp_fractional_scale_v1_listener scale_events = {.preferred_scale = preferred};
static void integer_scale(void *data, struct wl_surface *s, int32_t scale) {
    if (!fractional && scale > 0 && scale <= 8) set_scale(scale * 120);
}
static void output_event(void *data, struct wl_surface *s, struct wl_output *out) {}
static void transform(void *data, struct wl_surface *s, uint32_t tr) {}
static const struct wl_surface_listener surface_events_v6 = {
    .enter = output_event, .leave = output_event, .preferred_buffer_scale = integer_scale,
    .preferred_buffer_transform = transform
};
static void global(void *data, struct wl_registry *r, uint32_t id, const char *name, uint32_t version) {
    if (!strcmp(name, "wl_compositor")) compositor = wl_registry_bind(r, id, &wl_compositor_interface, MIN(6u, version));
    else if (!strcmp(name, "wp_viewporter")) viewporter = wl_registry_bind(r, id, &wp_viewporter_interface, 1);
    else if (!strcmp(name, "wp_fractional_scale_manager_v1"))
        scale_manager = wl_registry_bind(r, id, &wp_fractional_scale_manager_v1_interface, 1);
    else if (!strcmp(name, "wl_shm")) shm = wl_registry_bind(r, id, &wl_shm_interface, 1);
    else if (!strcmp(name, shell_interface.name)) shell = wl_registry_bind(r, id, &shell_interface, 1);
    else if (!benchmark && !seat && !strcmp(name, "wl_seat")) {
        seat_id = id;
        seat = wl_registry_bind(r, id, &wl_seat_interface, MIN(4u, version));
        wl_seat_add_listener(seat, &seat_events, NULL);
    }
}
static void removed(void *data, struct wl_registry *r, uint32_t id) {
    if (id == seat_id) cancelled = true;
}
static const struct wl_registry_listener globals = {global, removed};

static bool show(void) {
    if (!surface) {
        surface = wl_compositor_create_surface(compositor);
        wl_surface_add_listener(surface, &surface_events_v6, NULL);
        if (viewporter) viewport = wp_viewporter_get_viewport(viewporter, surface);
        if (viewport && scale_manager) {
            fraction = wp_fractional_scale_manager_v1_get_fractional_scale(scale_manager, surface);
            wp_fractional_scale_v1_add_listener(fraction, &scale_events, NULL);
        }
        role = wl_proxy_marshal_flags(shell, 0, &layer_surface_interface, 1, 0,
                                      NULL, surface, NULL, LAYER_OVERLAY, "cloncher-ec");
        if (!role) return false;
        wl_proxy_add_listener(role, (void (**)(void))&layer_events, NULL);
        // Wayland only delivers pointer events inside our own surface.
        // Transparent margins catch outside clicks on the launcher's output.
        wl_proxy_marshal_flags(role, SET_ANCHOR, NULL, 1, 0,
                               ANCHOR_TOP | ANCHOR_BOTTOM | ANCHOR_LEFT | ANCHOR_RIGHT);
        wl_proxy_marshal_flags(role, SET_SIZE, NULL, 1, 0, 0u, 0u);
        wl_proxy_marshal_flags(role, SET_EXCLUSIVE_ZONE, NULL, 1, 0, -1);
        wl_proxy_marshal_flags(role, SET_KEYBOARD_INTERACTIVITY, NULL, 1, 0,
                               benchmark ? KEYBOARD_NONE : KEYBOARD_EXCLUSIVE);
        if (benchmark) {
            struct wl_region *empty = wl_compositor_create_region(compositor);
            wl_surface_set_input_region(surface, empty);
            wl_region_destroy(empty);
        }
    }
    if (!configured) wl_surface_commit(surface);
    return true;
}

static void hide(void) {
    if (fraction) wp_fractional_scale_v1_destroy(fraction);
    if (viewport) wp_viewport_destroy(viewport);
    fraction = NULL;
    viewport = NULL;
    fractional = redraw = false;
    scale120 = 120;
    panel_w = panel_h = 0;
    if (role) wl_proxy_marshal_flags(role, DESTROY, NULL, 1, WL_MARSHAL_FLAG_DESTROY);
    if (surface) wl_surface_destroy(surface);
    role = NULL;
    surface = NULL;
    focused = configured = enter_queued = hovering = false;
    repeat_at = 0;
    while (!g_queue_is_empty(&events)) json_object_put(g_queue_pop_head(&events));
    if (display && wl_display_flush(display) < 0) failed = true;
}

// One read-only status batch per invocation. Start only after submitting
// the menu, and multiplex its stdout with input rather than blocking on it.
static int start_status(json_object *batch) {
    const char *root = getenv("CLONCHER_ROOT");
    if (!root) return -1;
    char *script = g_build_filename(root, "enchant/host/probes.py", NULL);
    char *argv[] = {"/usr/bin/python3", "-S", script,
                    (char *)json_object_to_json_string_ext(batch, JSON_C_TO_STRING_PLAIN), NULL};
    int fd = -1;
    g_spawn_async_with_pipes(NULL, argv, NULL, G_SPAWN_STDERR_TO_DEV_NULL,
                             NULL, NULL, NULL, NULL, &fd, NULL, NULL);
    g_free(script);
    return fd;
}

// The worker waits for one reply per line. Keep dispatching even while it computes.
static int run(int from, FILE *to) {
    struct pollfd fds[] = {{from, POLLIN, 0}, {-1, POLLIN, 0}, {-1, POLLIN, 0}};
    if (!png) {
        display = wl_display_connect(NULL);
        if (!display) return 2;
        struct wl_registry *registry = wl_display_get_registry(display);
        wl_registry_add_listener(registry, &globals, NULL);
        if (wl_display_roundtrip(display) < 0 || !compositor || !shell || !shm || (!benchmark && !seat))
            return 2;
        fds[1].fd = wl_display_get_fd(display);
    }
    GString *line = g_string_new(NULL);
    GString *status = NULL;
    bool collect = false;
    json_object *frame = NULL, *last = NULL;
    gint64 next_tick = 0;
    int result = 2, w = 0, h = 0;
    while (!failed && !cancelled) {
        if (frame && (png || configured)) {
            if (!submit(frame)) break;
            if (benchmark) {
                struct timespec now;
                clock_gettime(CLOCK_MONOTONIC, &now);
                printf("%lld\n", (long long)now.tv_sec * 1000000000 + now.tv_nsec);
                fflush(stdout);
            }
            if (benchmark || png) { result = 0; break; }
            json_object_put(last);
            last = frame;
            frame = NULL;
            if (!status && json_object_is_type(at(last, 6), json_type_array)) {
                status = g_string_new(NULL);
                fds[2].fd = start_status(at(last, 6));
            }
            waiting = !strcmp(str(last, 0), "frame");
            next_tick = !strcmp(str(last, 0), "progress") ? g_get_monotonic_time() + 50000 : 0;
            if (!waiting && (fputs("true\n", to) < 0 || fflush(to))) { result = -1; break; }
        } else if (redraw && last && configured && !submit(last)) {
            break;
        }
        if (waiting && !g_queue_is_empty(&events)) {
            json_object *event = g_queue_pop_head(&events);
            if (!strcmp(str(event, 0), "Return") || !strcmp(str(event, 0), "KP_Enter"))
                enter_queued = false;
            int n = fprintf(to, "%s\n", json_object_to_json_string_ext(event, JSON_C_TO_STRING_PLAIN));
            json_object_put(event);
            if (n < 0 || fflush(to)) { result = -1; break; }
            waiting = false;
        } else if (status && fds[2].fd < 0 &&
                   (collect || (waiting && json_object_get_boolean(at(last, 5))))) {
            json_object *replies = json_tokener_parse(status->str);
            const char *json = json_object_is_type(replies, json_type_array)
                ? json_object_to_json_string_ext(replies, JSON_C_TO_STRING_PLAIN) : "[]";
            int n = fprintf(to, collect ? "%s\n" : "[\"Status\",%s]\n", json);
            json_object_put(replies);
            g_string_free(status, TRUE);
            status = NULL;
            waiting = collect = false;
            if (n < 0 || fflush(to)) { result = -1; break; }
        }
        if (display && wl_display_flush(display) < 0) break;
        // The worker is blocked in the scan. Animate without asking it for
        // more frames, and stop ticking as soon as the results arrive.
        gint64 deadline = waiting ? repeat_at : next_tick;
        int delay = deadline ? MAX(0, (deadline - g_get_monotonic_time() + 999) / 1000) : -1;
        if (poll(fds, 3, delay) < 0) {
            if (errno == EINTR) continue;
            break;
        }
        if (fds[1].revents && wl_display_dispatch(display) < 0) break;
        // Process a pending release first. Never accumulate missed repeats
        // while the worker is busy, or replay navigation after key-up.
        if (waiting && repeat_at && g_queue_is_empty(&events) && !cancelled && !failed) {
            gint64 now = g_get_monotonic_time();
            if (now >= repeat_at) {
                queue_key(repeat_code, true);
                repeat_at = now + MAX(1000, G_USEC_PER_SEC / repeat_rate);
            }
        }
        if (fds[2].revents) {
            char chunk[8192];
            ssize_t len = read(fds[2].fd, chunk, sizeof chunk);
            if (len > 0) g_string_append_len(status, chunk, len);
            if ((len <= 0 && !(len < 0 && errno == EINTR)) || status->len > 4194304) {
                close(fds[2].fd);
                fds[2].fd = -1;
            }
        }
        if (next_tick && !fds[0].revents && !cancelled && !failed &&
            g_get_monotonic_time() >= next_tick) {
            if (!submit(last)) break;
            next_tick = g_get_monotonic_time() + 50000;
        }
        if (!fds[0].revents || cancelled || failed) continue;
        char buf[8192];
        ssize_t n = read(from, buf, sizeof buf);
        if (!n) { result = -1; break; }
        if (n < 0 || frame || waiting) break;
        g_string_append_len(line, buf, n);
        if (line->len > 16 * 1024 * 1024) break;
        if (buf[n - 1] != '\n') continue;
        frame = json_tokener_parse(line->str);
        g_string_truncate(line, 0);
        if (!json_object_is_type(frame, json_type_array)) break;
        if (!strcmp(str(frame, 0), "collect") && status) {
            collect = true;
            json_object_put(frame);
            frame = NULL;
            continue;
        }
        if (!strcmp(str(frame, 0), "typeahead")) {
            // Only drain consecutive printable edits; shortcuts, navigation
            // and control keys stay in order and never become query text.
            GString *typed = g_string_new(NULL);
            while (!g_queue_is_empty(&events)) {
                json_object *ev = g_queue_peek_head(&events);
                const char *ch = str(ev, 1);
                if (!*ch || !strcmp(ch, ";") || json_object_get_boolean(at(ev, 2)) ||
                    json_object_get_boolean(at(ev, 3))) break;
                g_string_append(typed, ch);
                json_object_put(g_queue_pop_head(&events));
            }
            json_object *text = json_object_new_string(typed->str);
            g_string_free(typed, TRUE);
            int n = fprintf(to, "%s\n", json_object_to_json_string(text));
            json_object_put(text);
            json_object_put(frame);
            frame = NULL;
            if (n < 0 || fflush(to)) { result = -1; break; }
            continue;
        }
        if (!strcmp(str(frame, 0), "hide")) {
            next_tick = 0;
            hide();
            json_object_put(last);
            last = NULL;
            json_object_put(frame);
            frame = NULL;
            if (fputs("true\n", to) < 0 || fflush(to)) { result = -1; break; }
            continue;
        }
        if ((strcmp(str(frame, 0), "frame") && strcmp(str(frame, 0), "pending") &&
             strcmp(str(frame, 0), "progress")) ||
            !json_object_is_type(at(frame, 3), json_type_array)) break;
        w = json_object_get_int(at(frame, 1));
        h = json_object_get_int(at(frame, 2));
        if (w <= 0 || h <= 0 || w > 8192 || h > 8192 || (!png && !show())) break;
        // A one-shot producer may exit before the initial configure arrives.
        if (benchmark) fds[0].fd = -1;
    }
    json_object_put(frame);
    json_object_put(last);
    if (fds[2].fd >= 0) close(fds[2].fd);
    if (status) g_string_free(status, TRUE);
    g_string_free(line, TRUE);
    return cancelled ? 1 : result;
}

int display_run(int from, FILE *to, bool measure, const char *path) {
    benchmark = measure;
    png = path;
    if (!FT_Init_FreeType(&ft) && !FT_New_Face(ft, FONT_PATH, 0, &face))
        font_face = cairo_ft_font_face_create_for_ft_face(face, 0);
    int result = run(from, to);
    hide();
    xkb_state_unref(state);
    if (display) wl_display_disconnect(display);
    return result;
}
