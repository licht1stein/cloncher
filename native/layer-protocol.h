#pragma once
#include <wayland-client.h>

/* The version 1 requests used by this adapter. The unused get_popup
 * slot stays in the table to preserve the subsequent wire opcodes. */
static const struct wl_interface layer_surface_interface;
static const struct wl_interface *get_surface_types[] = {
    &layer_surface_interface, &wl_surface_interface, &wl_output_interface, NULL, NULL
};
static const struct wl_message shell_requests[] = {
    {"get_layer_surface", "no?ous", get_surface_types}
};
static const struct wl_interface shell_interface = {
    "zwlr_layer_shell_v1", 1, 1, shell_requests, 0, NULL
};
static const struct wl_message surface_requests[] = {
    {"set_size", "uu", NULL},
    {"set_anchor", "u", NULL},
    {"set_exclusive_zone", "i", NULL},
    {"set_margin", "iiii", NULL},
    {"set_keyboard_interactivity", "u", NULL},
    {"get_popup", "o", NULL},
    {"ack_configure", "u", NULL},
    {"destroy", "", NULL}
};
static const struct wl_message surface_events[] = {
    {"configure", "uuu", NULL}, {"closed", "", NULL}
};
static const struct wl_interface layer_surface_interface = {
    "zwlr_layer_surface_v1", 1, 8, surface_requests, 2, surface_events
};

enum {
    SET_SIZE = 0, SET_ANCHOR = 1, SET_EXCLUSIVE_ZONE = 2, SET_MARGIN = 3,
    SET_KEYBOARD_INTERACTIVITY = 4, ACK_CONFIGURE = 6, DESTROY = 7,
    ANCHOR_TOP = 1, ANCHOR_BOTTOM = 2, ANCHOR_LEFT = 4, ANCHOR_RIGHT = 8,
    KEYBOARD_NONE = 0, KEYBOARD_EXCLUSIVE = 1, LAYER_OVERLAY = 3
};
