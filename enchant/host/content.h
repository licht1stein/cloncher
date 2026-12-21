#pragma once

#include <locale.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wchar.h>
#include <wctype.h>
#include <ft2build.h>
#include FT_FREETYPE_H
#include <xkbcommon/xkbcommon.h>

enum { CONTENT_ROW = 40, CONTENT_TOP = 100, CONTENT_LIMIT = 1024 };

static struct {
    struct xkb_context *context;
    struct xkb_state *keys;
    FT_Library library;
    FT_Face face;
    wchar_t *prompt, query[CONTENT_LIMIT];
    size_t cursor;
    struct { wchar_t *text, *lower; } *labels;
    int *matches;
    int count, visible, rows, found, selected, first;
} content;

static void *content_resize(void *ptr, size_t bytes)
{
    void *result = realloc(ptr, bytes);
    if (!result) exit(2);
    return result;
}

static wchar_t *content_decode(const char *s)
{
    wchar_t *text = content_resize(NULL, (strlen(s) + 1) * sizeof *text);
    wchar_t *out = text;
    mbstate_t state = {0};
    while (*s) {
        size_t n = mbrtowc(out, s, MB_CUR_MAX, &state);
        if (n == (size_t)-1 || n == (size_t)-2) {
            state = (mbstate_t){0};
            *out = L'\ufffd';
            n = 1;
        }
        ++out;
        s += n;
    }
    *out = 0;
    return text;
}

static wchar_t content_prefix(void)
{
    wchar_t c = content.query[0];
    return content.visible >= 0 && c && wcschr(L"/@=", c) ? c : 0;
}

static void content_filter(void)
{
    content.selected = content.first = content.found = 0;
    if (content_prefix()) return;

    wchar_t words[CONTENT_LIMIT], *save;
    wcscpy(words, content.query);
    for (wchar_t *p = words; *p; ++p) *p = towlower(*p);
    wchar_t *word = wcstok(words, L" \t", &save);
    int n = content.count;
    if (!word && content.visible >= 0 && content.visible < n) n = content.visible;
    for (int i = 0; i < n; ++i) content.matches[i] = i;
    while (word && n) {
        int kept = 0;
        for (int i = 0; i < n; ++i) {
            int index = content.matches[i];
            if (wcsstr(content.labels[index].lower, word)) content.matches[kept++] = index;
        }
        n = kept;
        word = wcstok(NULL, L" \t", &save);
    }
    content.found = n;
}

static void content_init(const char *prompt, int visible, FILE *input)
{
    if (!setlocale(LC_CTYPE, "C.UTF-8") ||
        !(content.context = xkb_context_new(XKB_CONTEXT_NO_FLAGS)) ||
        FT_Init_FreeType(&content.library) ||
        FT_New_Face(content.library, FONT_PATH, 0, &content.face)) exit(2);
    content.prompt = content_decode(prompt);
    content.visible = visible;
    char *line = NULL;
    size_t size = 0, capacity = 0;
    while (getline(&line, &size, input) >= 0) {
        if ((size_t)content.count == capacity) {
            capacity = capacity ? capacity * 2 : 64;
            content.labels = content_resize(content.labels, capacity * sizeof *content.labels);
        }
        line[strcspn(line, "\r\n")] = 0;
        int i = content.count++;
        wchar_t *text = content.labels[i].text = content_decode(line);
        wchar_t *lower = content.labels[i].lower =
            content_resize(NULL, (wcslen(text) + 1) * sizeof *lower);
        while (*text) *lower++ = towlower(*text++);
        *lower = 0;
    }
    free(line);
    if (ferror(input)) exit(2);
    content.matches = content_resize(NULL, (content.count + 1u) * sizeof *content.matches);
    content_filter();
    content.rows = content.found > 9 ? 9 : content.found ? content.found : 1;
}

static int content_height(void)
{
    return CONTENT_TOP + content.rows * CONTENT_ROW + 14;
}

static void content_keymap(int fd, size_t size)
{
    char *map = mmap(NULL, size, PROT_READ, MAP_PRIVATE, fd, 0);
    close(fd);
    if (map == MAP_FAILED) exit(2);
    struct xkb_keymap *keymap = xkb_keymap_new_from_buffer(content.context, map,
        size - (map[size - 1] == '\0'), XKB_KEYMAP_FORMAT_TEXT_V1, XKB_KEYMAP_COMPILE_NO_FLAGS);
    munmap(map, size);
    if (!keymap) exit(2);
    xkb_state_unref(content.keys);
    content.keys = xkb_state_new(keymap);
    xkb_keymap_unref(keymap);
    if (!content.keys) exit(2);
}

static void content_modifiers(uint32_t depressed, uint32_t latched, uint32_t locked, uint32_t group)
{
    if (content.keys) xkb_state_update_mask(content.keys, depressed, latched, locked, 0, 0, group);
}

static int content_key(uint32_t evdev_key)
{
    if (!content.keys) return 0;
    xkb_keycode_t code = evdev_key + 8;
    xkb_keysym_t sym = xkb_state_key_get_one_sym(content.keys, code);
    int ctrl = xkb_state_mod_name_is_active(content.keys, XKB_MOD_NAME_CTRL, XKB_STATE_MODS_EFFECTIVE);
    wchar_t *q = content.query;
    size_t pos = content.cursor, len = wcslen(q);
    int step = 0;
    switch (sym) {
    case XKB_KEY_Escape: return -1;
    case XKB_KEY_Return:
    case XKB_KEY_KP_Enter:
        if (content_prefix()) printf("%ls", q);
        else if (content.found) printf("%d", content.matches[content.selected]);
        else return 0;
        fflush(stdout);
        return 1;
    case XKB_KEY_Up: step = -1; break;
    case XKB_KEY_Down: step = 1; break;
    case XKB_KEY_Page_Up: step = -content.rows; break;
    case XKB_KEY_Page_Down: step = content.rows; break;
    case XKB_KEY_Left: if (pos) --content.cursor; return 0;
    case XKB_KEY_Right: if (pos < len) ++content.cursor; return 0;
    case XKB_KEY_Home: content.cursor = 0; return 0;
    case XKB_KEY_End: content.cursor = len; return 0;
    case XKB_KEY_BackSpace:
        if (!pos) return 0;
        if (ctrl) {
            while (pos && iswspace(q[pos - 1])) --pos;
            while (pos && !iswspace(q[pos - 1])) --pos;
        } else --pos;
        wmemmove(q + pos, q + content.cursor, len - content.cursor + 1);
        content.cursor = pos;
        break;
    case XKB_KEY_Delete:
        if (pos == len) return 0;
        wmemmove(q + pos, q + pos + 1, len - pos);
        break;
    default: {
        if (ctrl && sym == XKB_KEY_u) {
            q[0] = 0;
            content.cursor = 0;
            break;
        }
        uint32_t c = xkb_state_key_get_utf32(content.keys, code);
        if (ctrl || !iswprint(c) || len + 1 >= CONTENT_LIMIT) return 0;
        wmemmove(q + pos + 1, q + pos, len - pos + 1);
        q[content.cursor++] = c;
    }
    }
    if (!step) content_filter();
    else if (content.found) {
        int next = content.selected + step;
        content.selected = next < 0 ? 0 : next >= content.found ? content.found - 1 : next;
        if (content.selected < content.first) content.first = content.selected;
        if (content.selected >= content.first + content.rows)
            content.first = content.selected - content.rows + 1;
    }
    return 0;
}

struct content_canvas { uint32_t *pixels; int width, height; };

static void content_box(struct content_canvas b, int x, int y, int w, int h, int r, uint32_t color)
{
    for (int j = 0; j < h; ++j) {
        if (y + j < 0 || y + j >= b.height) continue;
        int dy = j < r ? r - j - 1 : j >= h - r ? j - (h - r) : 0;
        int inset = 0;
        while ((r - inset) * (r - inset) + dy * dy > r * r) ++inset;
        for (int i = x + inset; i < x + w - inset && i < b.width; ++i)
            if (i >= 0) b.pixels[(y + j) * b.width + i] = color;
    }
}

/* A null canvas measures advances. Glyphs always sit on opaque surfaces. */
static int content_text(struct content_canvas b, const wchar_t *s, int x, int baseline,
                        int right, int size, uint32_t color)
{
    FT_Face face = content.face;
    FT_Set_Pixel_Sizes(face, 0, size);
    for (; *s && x < right; ++s) {
        if (FT_Load_Char(face, *s, b.pixels ? FT_LOAD_RENDER : FT_LOAD_DEFAULT)) continue;
        FT_GlyphSlot g = face->glyph;
        FT_Bitmap *bm = &g->bitmap;
        if (b.pixels && bm->pixel_mode == FT_PIXEL_MODE_GRAY) {
            for (int j = 0; j < (int)bm->rows; ++j) {
                int y = baseline - g->bitmap_top + j;
                if (y < 0 || y >= b.height) continue;
                for (int i = 0; i < (int)bm->width; ++i) {
                    int px = x + g->bitmap_left + i;
                    if (px < 0 || px >= right || px >= b.width) continue;
                    uint32_t *dst = b.pixels + y * b.width + px;
                    unsigned a = bm->buffer[j * bm->pitch + i];
                    uint32_t result = 0xff000000;
                    for (int shift = 0; shift < 24; shift += 8)
                        result |= ((((color >> shift) & 255) * a +
                                    ((*dst >> shift) & 255) * (255 - a)) / 255) << shift;
                    *dst = result;
                }
            }
        }
        x += g->advance.x >> 6;
    }
    return x;
}

static void content_draw(uint32_t *pixels, int width, int height)
{
    struct content_canvas b = {pixels, width, height};
    const uint32_t accent = 0xffa8dcff, ink = 0xfff1f5fc, muted = 0xff9aaac0;
    memset(pixels, 0, (size_t)width * height * sizeof *pixels);
    content_box(b, 0, 0, width, height, 20, 0xff465269);
    content_box(b, 1, 1, width - 2, height - 2, 19, 0xff171c26);
    content_text(b, content.prompt, 24, 31, width - 120, 17, ink);
    wchar_t prefix = content_prefix(), counter[40];
    if (!prefix) {
        swprintf(counter, 40, L"%d / %d", content.found ? content.selected + 1 : 0, content.found);
        int n = content_text((struct content_canvas){0}, counter, 0, 0, width, 13, muted);
        content_text(b, counter, width - 24 - n, 30, width - 20, 13, muted);
    }
    content_box(b, 16, 45, width - 32, 44, 11, 0xff6389aa);
    content_box(b, 17, 46, width - 34, 42, 10, 0xff10151e);
    wchar_t saved = content.query[content.cursor];
    content.query[content.cursor] = 0;
    int caret = content_text((struct content_canvas){0}, content.query, 0, 0, INT32_MAX, 17, ink);
    content.query[content.cursor] = saved;
    int start = 32;
    if (start + caret > width - 34) start = width - 34 - caret;
    struct content_canvas field = {pixels + 29, width, height};
    if (content.query[0])
        content_text(field, content.query, start - 29, 73, width - 58, 17, ink);
    else
        content_text(b, content.visible < 0 ? L"Filter…" : L"Search…     / Files     @ Projects     = Calculate",
                     38, 73, width - 30, 16, muted);
    content_box(b, start + caret, 56, 2, 22, 0, accent);

    if (!content.found) {
        const wchar_t *message = prefix == '/' ? L"Enter to search files" :
            prefix == '@' ? L"Enter to search projects" : prefix == '=' ? L"Enter to calculate" :
            content.query[0] ? L"No matches" : L"Type to search";
        content_text(b, message, 30, CONTENT_TOP + 25, width - 30, 15, muted);
    }
    for (int row = 0; row < content.rows && content.first + row < content.found; ++row) {
        int i = content.first + row, y = CONTENT_TOP + row * CONTENT_ROW;
        int active = i == content.selected;
        if (active) {
            content_box(b, 14, y + 1, width - 28, CONTENT_ROW - 2, 10, 0xff2b4059);
            content_box(b, 20, y + 11, 3, 18, 1, accent);
            content_text(b, L"Enter", width - 66, y + 25, width - 18, 13, accent);
        }
        wchar_t *label = content.labels[content.matches[i]].text;
        wchar_t *detail = wcsstr(label, L"   ·   ");
        int right = width - (active ? 80 : 30);
        if (detail) *detail = 0;
        int end = content_text(b, label, 33, y + 26, right, 16, active ? ink : 0xffd5deec);
        if (detail) {
            *detail = L' ';
            content_text(b, detail + 7, end + 16, y + 25, right, 14, active ? accent : muted);
        }
    }
}
