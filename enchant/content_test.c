/* Headless regression checks for the experimental C layer, without a compositor. */
#define main layer_main
#include "host/layer.c"
#undef main
#include <assert.h>

int main(void) {
    FILE *input = tmpfile();
    assert(input);
    for (int i = 0; i < 16; ++i) fprintf(input, "Row %d   ·   test\n", i);
    rewind(input);
    content_init("Menu", 10, input);
    fclose(input);
    assert(content.found == 10 && content.rows == 9);
    struct xkb_rule_names rules = {.layout = "us"};
    struct xkb_keymap *map = xkb_keymap_new_from_names(content.context, &rules, 0);
    assert(map);
    content.keys = xkb_state_new(map);
    assert(content.keys);
    xkb_keymap_unref(map);
    for (int i = 0; i < 20; ++i) content_key(108); /* Down */
    assert(content.selected == 9 && content.first == 1);
    content_key(104); /* Page Up */
    assert(content.selected == 0 && content.first == 0);
    wcscpy(content.query, L"ROW 15");
    content.cursor = wcslen(content.query);
    content_filter();
    assert(content.found == 1 && content.matches[0] == 15);
    height = content_height();
    size_t count = (size_t)width * height;
    uint32_t *pixels = calloc(count, sizeof *pixels);
    assert(pixels);
    content_draw(pixels, width, height);
    assert(pixels[width * 110 + 32] == 0xff2b4059);
    assert(!wcscmp(content.labels[15].text, L"Row 15   ·   test"));
    free(pixels);
    wcscpy(content.query, L"/files");
    content_filter();
    assert(content_prefix() == '/' && !content.found);
    frames[0].busy = frames[1].busy = true;
    submit();
    assert(dirty && status == -1);
    released(&frames[0], NULL);
    assert(!frames[0].busy && frames[1].busy);
    puts("Experimental layer: filtering, scrolling, drawing and busy frames passed");
    return 0;
}
