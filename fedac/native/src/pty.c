#define _GNU_SOURCE
#include "pty.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <fcntl.h>
#include <errno.h>
#include <signal.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <pty.h>
#include <termios.h>
#include <poll.h>

extern void ac_log(const char *fmt, ...);
extern int ac_log_stderr_muted;

// Standard ANSI 16-color palette
static const uint8_t ansi_colors[16][3] = {
    {  0,   0,   0},   // 0  black
    {170,   0,   0},   // 1  red
    {  0, 170,   0},   // 2  green
    {170,  85,   0},   // 3  yellow/brown
    {  0,   0, 170},   // 4  blue
    {170,   0, 170},   // 5  magenta
    {  0, 170, 170},   // 6  cyan
    {170, 170, 170},   // 7  white (light gray)
    { 85,  85,  85},   // 8  bright black (dark gray)
    {255,  85,  85},   // 9  bright red
    { 85, 255,  85},   // 10 bright green
    {255, 255,  85},   // 11 bright yellow
    { 85,  85, 255},   // 12 bright blue
    {255,  85, 255},   // 13 bright magenta
    { 85, 255, 255},   // 14 bright cyan
    {255, 255, 255},   // 15 bright white
};

void pty_color_to_rgb(int color_index, int bold, uint8_t *r, uint8_t *g, uint8_t *b) {
    if (color_index < 0 || color_index > 15) {
        // Default: white fg or black bg
        *r = *g = *b = (color_index == PTY_COLOR_DEFAULT_FG) ? 170 : 0;
        return;
    }
    // Bold promotes colors 0-7 to 8-15
    int idx = color_index;
    if (bold && idx < 8) idx += 8;
    *r = ansi_colors[idx][0];
    *g = ansi_colors[idx][1];
    *b = ansi_colors[idx][2];
}

// A cleared cell takes the background in force (BCE), its RGB included, so a
// program that paints its own ground by erasing gets that ground.
static ACPtyCell blank_cell(const ACPty *pty) {
    ACPtyCell c = {' ', PTY_COLOR_DEFAULT_FG, pty->cur_bg, 0, 1};
    c.bg_r = pty->cur_bg_r; c.bg_g = pty->cur_bg_g; c.bg_b = pty->cur_bg_b;
    return c;
}

// Column widths, the table Aesel's renderer counts by (aesel/src/render.mjs
// ZERO and WIDE): a program lays its lines out by this, so the grid has to
// place by it too.
static int in_ranges(uint32_t cp, const uint32_t (*r)[2], int n) {
    for (int i = 0; i < n; i++) if (cp >= r[i][0] && cp <= r[i][1]) return 1;
    return 0;
}
static int cp_width(uint32_t cp) {
    static const uint32_t zero[][2] = {
        {0x0300, 0x036f}, {0x200b, 0x200f}, {0x20d0, 0x20f0}, {0xfe00, 0xfe0f},
    };
    static const uint32_t wide[][2] = {
        {0x1100, 0x115f}, {0x231a, 0x231b}, {0x2329, 0x232a}, {0x23e9, 0x23ec},
        {0x23f0, 0x23f0}, {0x23f3, 0x23f3}, {0x25fd, 0x25fe}, {0x2614, 0x2615},
        {0x2648, 0x2653}, {0x267f, 0x267f}, {0x2693, 0x2693}, {0x26a1, 0x26a1},
        {0x26aa, 0x26ab}, {0x26bd, 0x26be}, {0x26c4, 0x26c5}, {0x26ce, 0x26ce},
        {0x26d4, 0x26d4}, {0x26ea, 0x26ea}, {0x26f2, 0x26f3}, {0x26f5, 0x26f5},
        {0x26fa, 0x26fa}, {0x26fd, 0x26fd}, {0x2705, 0x2705}, {0x270a, 0x270b},
        {0x2728, 0x2728}, {0x274c, 0x274c}, {0x274e, 0x274e}, {0x2753, 0x2755},
        {0x2757, 0x2757}, {0x2795, 0x2797}, {0x27b0, 0x27b0}, {0x27bf, 0x27bf},
        {0x2b1b, 0x2b1c}, {0x2b50, 0x2b50}, {0x2b55, 0x2b55}, {0x2e80, 0x303e},
        {0x3041, 0x33ff}, {0x3400, 0x4dbf}, {0x4e00, 0x9fff}, {0xa000, 0xa4cf},
        {0xa960, 0xa97f}, {0xac00, 0xd7a3}, {0xf900, 0xfaff}, {0xfe10, 0xfe19},
        {0xfe30, 0xfe6f}, {0xff00, 0xff60}, {0xffe0, 0xffe6}, {0x1f000, 0x1faff},
        {0x20000, 0x3fffd},
    };
    if (cp < 0x300) return 1;
    if (in_ranges(cp, zero, sizeof(zero) / sizeof(zero[0]))) return 0;
    return in_ranges(cp, wide, sizeof(wide) / sizeof(wide[0])) ? 2 : 1;
}

void pty_clear(ACPty *pty) {
    for (int y = 0; y < pty->rows; y++) {
        for (int x = 0; x < pty->cols; x++) {
            pty->grid[y][x] = (ACPtyCell){' ', PTY_COLOR_DEFAULT_FG, PTY_COLOR_DEFAULT_BG, 0, 1};
        }
    }
    pty->cursor_x = 0;
    pty->cursor_y = 0;
    pty->grid_dirty = 1;
}

static void scroll_up(ACPty *pty) {
    int top = pty->scroll_top;
    int bot = pty->scroll_bottom;
    // Move rows up by 1 within scroll region
    for (int y = top; y < bot; y++) {
        memcpy(pty->grid[y], pty->grid[y + 1], sizeof(ACPtyCell) * pty->cols);
        for (int x = 0; x < pty->cols; x++) pty->grid[y][x].dirty = 1;
    }
    // Clear bottom row
    for (int x = 0; x < pty->cols; x++) {
        pty->grid[bot][x] = (ACPtyCell){' ', PTY_COLOR_DEFAULT_FG, PTY_COLOR_DEFAULT_BG, 0, 1};
    }
    pty->grid_dirty = 1;
}

static void scroll_down(ACPty *pty) {
    int top = pty->scroll_top;
    int bot = pty->scroll_bottom;
    for (int y = bot; y > top; y--) {
        memcpy(pty->grid[y], pty->grid[y - 1], sizeof(ACPtyCell) * pty->cols);
        for (int x = 0; x < pty->cols; x++) pty->grid[y][x].dirty = 1;
    }
    for (int x = 0; x < pty->cols; x++) {
        pty->grid[top][x] = (ACPtyCell){' ', PTY_COLOR_DEFAULT_FG, PTY_COLOR_DEFAULT_BG, 0, 1};
    }
    pty->grid_dirty = 1;
}

static void put_char(ACPty *pty, uint32_t ch) {
    int width = cp_width(ch);
    // A joiner or a variation selector takes no column; a cell holds one code
    // point, so it is dropped and the glyph before it stands as it is.
    if (width == 0) return;
    // A two-column glyph that would straddle the right edge wraps whole.
    if (pty->cursor_x + width > pty->cols) {
        pty->cursor_x = 0;
        pty->cursor_y++;
        if (pty->cursor_y > pty->scroll_bottom) {
            pty->cursor_y = pty->scroll_bottom;
            scroll_up(pty);
        }
    }
    if (pty->cursor_y < 0) pty->cursor_y = 0;
    if (pty->cursor_y < pty->rows && pty->cursor_x < pty->cols) {
        ACPtyCell *c = &pty->grid[pty->cursor_y][pty->cursor_x];
        uint8_t fg = pty->cur_fg, bg = pty->cur_bg;
        uint8_t fr = pty->cur_fg_r, fgg = pty->cur_fg_g, fb = pty->cur_fg_b;
        uint8_t br = pty->cur_bg_r, bgg = pty->cur_bg_g, bb = pty->cur_bg_b;
        // Inverse and dim are settled here, in colours, so every piece that
        // reads the grid shows them without knowing the attributes.
        if (pty->cur_attr & PTY_ATTR_INVERSE) {
            uint8_t s;
            s = fg; fg = bg; bg = s;
            s = fr; fr = br; br = s; s = fgg; fgg = bgg; bgg = s; s = fb; fb = bb; bb = s;
        }
        if (pty->cur_attr & PTY_ATTR_DIM) {
            uint8_t r, g, b, r2, g2, b2;
            if (fg == 255) { r = fr; g = fgg; b = fb; } else pty_color_to_rgb(fg, pty->cur_bold, &r, &g, &b);
            if (bg == 255) { r2 = br; g2 = bgg; b2 = bb; } else pty_color_to_rgb(bg, 0, &r2, &g2, &b2);
            fg = 255;
            fr = (uint8_t)((r * 3 + r2 * 2) / 5); fgg = (uint8_t)((g * 3 + g2 * 2) / 5); fb = (uint8_t)((b * 3 + b2 * 2) / 5);
        }
        c->ch = ch;
        c->fg = fg;
        c->bg = bg;
        // The slot pieces read as "bold": bit 0 bold, then underline, strike, italic.
        c->bold = (pty->cur_bold ? 1 : 0)
                | (pty->cur_attr & PTY_ATTR_UNDERLINE ? 2 : 0)
                | (pty->cur_attr & PTY_ATTR_STRIKE ? 4 : 0)
                | (pty->cur_attr & PTY_ATTR_ITALIC ? 8 : 0);
        c->fg_r = fr; c->fg_g = fgg; c->fg_b = fb;
        c->bg_r = br; c->bg_g = bgg; c->bg_b = bb;
        c->dirty = 1;
        // The second column of a wide glyph: no character of its own (0), the
        // same ground, so a piece draws the glyph across both.
        if (width == 2 && pty->cursor_x + 1 < pty->cols) {
            ACPtyCell *n = c + 1;
            *n = *c;
            n->ch = 0;
        }
    }
    pty->cursor_x += width;
    pty->grid_dirty = 1;
}

// Parse CSI parameters: "1;2;3" → array of ints
static int parse_csi_params(const char *buf, int len, int *params, int max_params) {
    int count = 0;
    int val = 0;
    int has_val = 0;
    for (int i = 0; i < len && count < max_params; i++) {
        if (buf[i] >= '0' && buf[i] <= '9') {
            val = val * 10 + (buf[i] - '0');
            has_val = 1;
        } else if (buf[i] == ';') {
            params[count++] = has_val ? val : 0;
            val = 0;
            has_val = 0;
        }
    }
    if (has_val || count == 0) params[count++] = val;
    return count;
}

static void handle_sgr(ACPty *pty, int *params, int count) {
    for (int i = 0; i < count; i++) {
        int p = params[i];
        if (p == 0) {
            pty->cur_fg = PTY_COLOR_DEFAULT_FG;
            pty->cur_bg = PTY_COLOR_DEFAULT_BG;
            pty->cur_bold = 0;
            pty->cur_attr = 0;
        } else if (p == 1) {
            pty->cur_bold = 1;
        } else if (p == 2) {
            pty->cur_attr |= PTY_ATTR_DIM;
        } else if (p == 3) {
            pty->cur_attr |= PTY_ATTR_ITALIC;
        } else if (p == 4) {
            pty->cur_attr |= PTY_ATTR_UNDERLINE;
        } else if (p == 7) {
            pty->cur_attr |= PTY_ATTR_INVERSE;
        } else if (p == 9) {
            pty->cur_attr |= PTY_ATTR_STRIKE;
        } else if (p == 22) {
            pty->cur_bold = 0;
            pty->cur_attr &= ~PTY_ATTR_DIM;
        } else if (p == 23) {
            pty->cur_attr &= ~PTY_ATTR_ITALIC;
        } else if (p == 24) {
            pty->cur_attr &= ~PTY_ATTR_UNDERLINE;
        } else if (p == 27) {
            pty->cur_attr &= ~PTY_ATTR_INVERSE;
        } else if (p == 29) {
            pty->cur_attr &= ~PTY_ATTR_STRIKE;
        } else if (p >= 30 && p <= 37) {
            pty->cur_fg = p - 30;
        } else if (p == 39) {
            pty->cur_fg = PTY_COLOR_DEFAULT_FG;
        } else if (p >= 40 && p <= 47) {
            pty->cur_bg = p - 40;
        } else if (p == 49) {
            pty->cur_bg = PTY_COLOR_DEFAULT_BG;
        } else if (p >= 90 && p <= 97) {
            pty->cur_fg = p - 90 + 8;
        } else if (p >= 100 && p <= 107) {
            pty->cur_bg = p - 100 + 8;
        }
        // 256-color and truecolor support
        else if (p == 38 || p == 48) {
            if (i + 1 < count && params[i + 1] == 5) {
                // 256-color: \e[38;5;Nm
                if (i + 2 < count) {
                    int c = params[i + 2];
                    if (c < 16) {
                        if (p == 38) pty->cur_fg = c;
                        else pty->cur_bg = c;
                    } else if (c < 232) {
                        // 216-color cube (16-231): map to RGB
                        int ci = c - 16;
                        int cr = ci / 36, cg = (ci / 6) % 6, cb = ci % 6;
                        uint8_t r = cr ? 55 + cr * 40 : 0;
                        uint8_t g = cg ? 55 + cg * 40 : 0;
                        uint8_t b = cb ? 55 + cb * 40 : 0;
                        if (p == 38) { pty->cur_fg = 255; pty->cur_fg_r = r; pty->cur_fg_g = g; pty->cur_fg_b = b; }
                        else { pty->cur_bg = 255; pty->cur_bg_r = r; pty->cur_bg_g = g; pty->cur_bg_b = b; }
                    } else {
                        // Grayscale (232-255): 24 shades
                        uint8_t v = 8 + (c - 232) * 10;
                        if (p == 38) { pty->cur_fg = 255; pty->cur_fg_r = pty->cur_fg_g = pty->cur_fg_b = v; }
                        else { pty->cur_bg = 255; pty->cur_bg_r = pty->cur_bg_g = pty->cur_bg_b = v; }
                    }
                    i += 2;
                }
            } else if (i + 1 < count && params[i + 1] == 2) {
                // Truecolor: \e[38;2;R;G;Bm
                if (i + 4 < count) {
                    uint8_t r = params[i + 2], g = params[i + 3], b = params[i + 4];
                    if (p == 38) { pty->cur_fg = 255; pty->cur_fg_r = r; pty->cur_fg_g = g; pty->cur_fg_b = b; }
                    else { pty->cur_bg = 255; pty->cur_bg_r = r; pty->cur_bg_g = g; pty->cur_bg_b = b; }
                }
                i += 4;
            }
        }
    }
}

static void erase_in_line(ACPty *pty, int mode) {
    int y = pty->cursor_y;
    if (y < 0 || y >= pty->rows) return;
    int start = 0, end = pty->cols;
    if (mode == 0) start = pty->cursor_x;       // cursor to end
    else if (mode == 1) end = pty->cursor_x + 1; // start to cursor
    // mode == 2: entire line
    for (int x = start; x < end; x++) {
        pty->grid[y][x] = blank_cell(pty);
    }
    pty->grid_dirty = 1;
}

static void erase_in_display(ACPty *pty, int mode) {
    if (mode == 0) {
        // Cursor to end of screen
        erase_in_line(pty, 0);
        for (int y = pty->cursor_y + 1; y < pty->rows; y++) {
            for (int x = 0; x < pty->cols; x++)
                pty->grid[y][x] = blank_cell(pty);
        }
    } else if (mode == 1) {
        // Start to cursor
        for (int y = 0; y < pty->cursor_y; y++) {
            for (int x = 0; x < pty->cols; x++)
                pty->grid[y][x] = blank_cell(pty);
        }
        erase_in_line(pty, 1);
    } else if (mode == 2 || mode == 3) {
        // Entire screen
        for (int y = 0; y < pty->rows; y++) {
            for (int x = 0; x < pty->cols; x++)
                pty->grid[y][x] = blank_cell(pty);
        }
    }
    pty->grid_dirty = 1;
}

static void handle_csi(ACPty *pty, char final) {
    int params[16] = {0};
    int count = parse_csi_params(pty->csi_buf, pty->csi_len, params, 16);

    switch (final) {
    case 'A': // Cursor Up
        pty->cursor_y -= (params[0] ? params[0] : 1);
        if (pty->cursor_y < pty->scroll_top) pty->cursor_y = pty->scroll_top;
        break;
    case 'B': // Cursor Down
        pty->cursor_y += (params[0] ? params[0] : 1);
        if (pty->cursor_y > pty->scroll_bottom) pty->cursor_y = pty->scroll_bottom;
        break;
    case 'C': // Cursor Forward
        pty->cursor_x += (params[0] ? params[0] : 1);
        if (pty->cursor_x >= pty->cols) pty->cursor_x = pty->cols - 1;
        break;
    case 'D': // Cursor Back
        pty->cursor_x -= (params[0] ? params[0] : 1);
        if (pty->cursor_x < 0) pty->cursor_x = 0;
        break;
    case 'E': // Cursor Next Line
        pty->cursor_x = 0;
        pty->cursor_y += (params[0] ? params[0] : 1);
        if (pty->cursor_y > pty->scroll_bottom) pty->cursor_y = pty->scroll_bottom;
        break;
    case 'F': // Cursor Previous Line
        pty->cursor_x = 0;
        pty->cursor_y -= (params[0] ? params[0] : 1);
        if (pty->cursor_y < pty->scroll_top) pty->cursor_y = pty->scroll_top;
        break;
    case 'G': // Cursor Horizontal Absolute
        pty->cursor_x = (params[0] ? params[0] - 1 : 0);
        if (pty->cursor_x >= pty->cols) pty->cursor_x = pty->cols - 1;
        break;
    case 'H': case 'f': // Cursor Position
        pty->cursor_y = (count > 0 && params[0] ? params[0] - 1 : 0);
        pty->cursor_x = (count > 1 && params[1] ? params[1] - 1 : 0);
        if (pty->cursor_y >= pty->rows) pty->cursor_y = pty->rows - 1;
        if (pty->cursor_x >= pty->cols) pty->cursor_x = pty->cols - 1;
        break;
    case 'J': // Erase in Display
        erase_in_display(pty, params[0]);
        break;
    case 'K': // Erase in Line
        erase_in_line(pty, params[0]);
        break;
    case 'L': { // Insert Lines
        int n = params[0] ? params[0] : 1;
        for (int i = 0; i < n; i++) scroll_down(pty);
        break;
    }
    case 'M': { // Delete Lines
        int n = params[0] ? params[0] : 1;
        for (int i = 0; i < n; i++) scroll_up(pty);
        break;
    }
    case 'P': { // Delete Characters
        int n = params[0] ? params[0] : 1;
        int y = pty->cursor_y;
        if (y >= 0 && y < pty->rows) {
            for (int x = pty->cursor_x; x < pty->cols - n; x++)
                pty->grid[y][x] = pty->grid[y][x + n];
            for (int x = pty->cols - n; x < pty->cols; x++)
                pty->grid[y][x] = blank_cell(pty);
        }
        pty->grid_dirty = 1;
        break;
    }
    case 'S': { // Scroll Up
        int n = params[0] ? params[0] : 1;
        for (int i = 0; i < n; i++) scroll_up(pty);
        break;
    }
    case 'T': { // Scroll Down
        int n = params[0] ? params[0] : 1;
        for (int i = 0; i < n; i++) scroll_down(pty);
        break;
    }
    case 'd': // Cursor Vertical Absolute
        pty->cursor_y = (params[0] ? params[0] - 1 : 0);
        if (pty->cursor_y >= pty->rows) pty->cursor_y = pty->rows - 1;
        break;
    case 'm': // SGR (Select Graphic Rendition)
        handle_sgr(pty, params, count);
        break;
    case 'r': // Set Scroll Region
        pty->scroll_top = (count > 0 && params[0] ? params[0] - 1 : 0);
        pty->scroll_bottom = (count > 1 && params[1] ? params[1] - 1 : pty->rows - 1);
        if (pty->scroll_top < 0) pty->scroll_top = 0;
        if (pty->scroll_bottom >= pty->rows) pty->scroll_bottom = pty->rows - 1;
        pty->cursor_x = 0;
        pty->cursor_y = pty->scroll_top;
        break;
    case 'h': case 'l': { // Set/Reset Mode
        int set = (final == 'h');
        // DEC private modes have '?' prefix in csi_buf
        if (pty->csi_len > 0 && pty->csi_buf[0] == '?') {
            int p2[8] = {0}; int c2;
            c2 = parse_csi_params(pty->csi_buf + 1, pty->csi_len - 1, p2, 8);
            int p = c2 > 0 ? p2[0] : 0;
            if (p == 25) {
                // DECTCEM: show/hide cursor
                pty->cursor_visible = set;
            } else if (p == 1049 && set) {
                // Enter alternate screen: home cursor
                pty->cursor_x = 0;
                pty->cursor_y = 0;
            }
        }
        break;
    }
    case '@': { // Insert Characters
        int n = params[0] ? params[0] : 1;
        int y = pty->cursor_y;
        if (y >= 0 && y < pty->rows) {
            for (int x = pty->cols - 1; x >= pty->cursor_x + n; x--)
                pty->grid[y][x] = pty->grid[y][x - n];
            for (int x = pty->cursor_x; x < pty->cursor_x + n && x < pty->cols; x++)
                pty->grid[y][x] = blank_cell(pty);
        }
        pty->grid_dirty = 1;
        break;
    }
    case 'X': { // Erase Characters
        int n = params[0] ? params[0] : 1;
        int y = pty->cursor_y;
        if (y >= 0 && y < pty->rows) {
            for (int x = pty->cursor_x; x < pty->cursor_x + n && x < pty->cols; x++)
                pty->grid[y][x] = blank_cell(pty);
        }
        pty->grid_dirty = 1;
        break;
    }
    default:
        // Unknown CSI — ignore
        break;
    }
}

// Process a single byte through the VT100 state machine
static void process_byte(ACPty *pty, uint8_t b) {
    switch (pty->state) {
    case 0: // Normal
        if (b == 0x1B) {
            pty->state = 1; // ESC
        } else if (b == '\n') {
            pty->cursor_y++;
            if (pty->cursor_y > pty->scroll_bottom) {
                pty->cursor_y = pty->scroll_bottom;
                scroll_up(pty);
            }
        } else if (b == '\r') {
            pty->cursor_x = 0;
        } else if (b == '\t') {
            pty->cursor_x = (pty->cursor_x + 8) & ~7;
            if (pty->cursor_x >= pty->cols) pty->cursor_x = pty->cols - 1;
        } else if (b == '\b') {
            if (pty->cursor_x > 0) pty->cursor_x--;
        } else if (b == 0x07) {
            // BEL — ignore
        } else if (b >= 0xC0 && b < 0xFE) {
            // UTF-8 multi-byte sequence start
            if (b < 0xE0) { pty->utf8_cp = b & 0x1F; pty->utf8_remaining = 1; }
            else if (b < 0xF0) { pty->utf8_cp = b & 0x0F; pty->utf8_remaining = 2; }
            else { pty->utf8_cp = b & 0x07; pty->utf8_remaining = 3; }
        } else if (b >= 0x80 && b < 0xC0 && pty->utf8_remaining > 0) {
            // UTF-8 continuation byte
            pty->utf8_cp = (pty->utf8_cp << 6) | (b & 0x3F);
            pty->utf8_remaining--;
            if (pty->utf8_remaining == 0) {
                put_char(pty, pty->utf8_cp);
            }
        } else if (b >= 0x20 && b < 0x80) {
            // Printable ASCII
            put_char(pty, b);
        }
        break;

    case 1: // ESC received
        if (b == '[') {
            pty->state = 2; // CSI
            pty->csi_len = 0;
        } else if (b == ']') {
            pty->state = 3; // OSC
            pty->osc_len = 0;
        } else if (b == '7') {
            // Save cursor
            pty->saved_x = pty->cursor_x;
            pty->saved_y = pty->cursor_y;
            pty->saved_fg = pty->cur_fg;
            pty->saved_bg = pty->cur_bg;
            pty->saved_bold = pty->cur_bold;
            pty->saved_attr = pty->cur_attr;
            pty->saved_fg_rgb[0] = pty->cur_fg_r; pty->saved_fg_rgb[1] = pty->cur_fg_g; pty->saved_fg_rgb[2] = pty->cur_fg_b;
            pty->saved_bg_rgb[0] = pty->cur_bg_r; pty->saved_bg_rgb[1] = pty->cur_bg_g; pty->saved_bg_rgb[2] = pty->cur_bg_b;
            pty->state = 0;
        } else if (b == '8') {
            // Restore cursor
            pty->cursor_x = pty->saved_x;
            pty->cursor_y = pty->saved_y;
            pty->cur_fg = pty->saved_fg;
            pty->cur_bg = pty->saved_bg;
            pty->cur_bold = pty->saved_bold;
            pty->cur_attr = pty->saved_attr;
            pty->cur_fg_r = pty->saved_fg_rgb[0]; pty->cur_fg_g = pty->saved_fg_rgb[1]; pty->cur_fg_b = pty->saved_fg_rgb[2];
            pty->cur_bg_r = pty->saved_bg_rgb[0]; pty->cur_bg_g = pty->saved_bg_rgb[1]; pty->cur_bg_b = pty->saved_bg_rgb[2];
            pty->state = 0;
        } else if (b == 'M') {
            // Reverse Index (scroll down)
            if (pty->cursor_y == pty->scroll_top) {
                scroll_down(pty);
            } else if (pty->cursor_y > 0) {
                pty->cursor_y--;
            }
            pty->state = 0;
        } else if (b == 'D') {
            // Index (scroll up)
            if (pty->cursor_y == pty->scroll_bottom) {
                scroll_up(pty);
            } else {
                pty->cursor_y++;
            }
            pty->state = 0;
        } else if (b == 'c') {
            // Full Reset
            pty_clear(pty);
            pty->cur_fg = PTY_COLOR_DEFAULT_FG;
            pty->cur_bg = PTY_COLOR_DEFAULT_BG;
            pty->cur_bold = 0;
            pty->cur_attr = 0;
            pty->scroll_top = 0;
            pty->scroll_bottom = pty->rows - 1;
            pty->state = 0;
        } else {
            pty->state = 0; // Unknown ESC sequence
        }
        break;

    case 2: // CSI
        if (b >= 0x40 && b <= 0x7E) {
            // Final byte
            handle_csi(pty, (char)b);
            pty->state = 0;
        } else if (pty->csi_len < (int)sizeof(pty->csi_buf) - 1) {
            pty->csi_buf[pty->csi_len++] = (char)b;
        }
        break;

    case 3: // OSC
        if (b == 0x07 || b == 0x1B) {
            // BEL or ESC ends the string. Titles and links are dropped; a
            // program asking for the default colours (OSC 10 and 11, "?")
            // is told them, so it can tell this is a dark terminal.
            pty->osc_buf[pty->osc_len] = '\0';
            if (pty->master_fd >= 0 && !strcmp(pty->osc_buf, "11;?")) {
                static const char reply[] = "\x1b]11;rgb:0000/0000/0000\x1b\\";
                if (write(pty->master_fd, reply, sizeof(reply) - 1) < 0) { /* the child is gone */ }
            } else if (pty->master_fd >= 0 && !strcmp(pty->osc_buf, "10;?")) {
                static const char reply[] = "\x1b]10;rgb:c0c0/c0c0/c0c0\x1b\\";
                if (write(pty->master_fd, reply, sizeof(reply) - 1) < 0) { /* the child is gone */ }
            }
            pty->state = (b == 0x1B) ? 1 : 0;
        } else if (b == '\\' && pty->osc_len > 0 && pty->osc_buf[pty->osc_len - 1] == 0x1B) {
            // ST (ESC \) terminates OSC
            pty->state = 0;
        } else if (pty->osc_len < (int)sizeof(pty->osc_buf) - 1) {
            pty->osc_buf[pty->osc_len++] = (char)b;
        }
        break;
    }
}

int pty_spawn(ACPty *pty, int cols, int rows, const char *cmd, char *const argv[]) {
    return pty_spawn_ex(pty, cols, rows, cmd, argv, 0, NULL);
}

int pty_spawn_ex(ACPty *pty, int cols, int rows, const char *cmd, char *const argv[],
                 int raw, const char *cwd) {
    memset(pty, 0, sizeof(*pty));
    pty->raw = raw ? 1 : 0;
    pty->cols = (cols > 0 && cols <= PTY_MAX_COLS) ? cols : 80;
    pty->rows = (rows > 0 && rows <= PTY_MAX_ROWS) ? rows : 24;
    pty->cur_fg = PTY_COLOR_DEFAULT_FG;
    pty->cur_bg = PTY_COLOR_DEFAULT_BG;
    pty->scroll_top = 0;
    pty->scroll_bottom = pty->rows - 1;
    pty->cursor_visible = 1;
    pty_clear(pty);

    // Pre-flight checks: log what we're about to spawn
    ac_log("[pty] spawning: cmd='%s' cols=%d rows=%d\n", cmd, pty->cols, pty->rows);
    for (int i = 0; argv[i]; i++) ac_log("[pty]   argv[%d]='%s'\n", i, argv[i]);

    // Check if command exists before forking
    if (access(cmd, X_OK) != 0 && cmd[0] != '/') {
        // Not an absolute path — check PATH
        const char *path = getenv("PATH");
        char check[512];
        int found = 0;
        if (path) {
            char pathcopy[1024];
            snprintf(pathcopy, sizeof(pathcopy), "%s", path);
            char *saveptr;
            for (char *dir = strtok_r(pathcopy, ":", &saveptr); dir; dir = strtok_r(NULL, ":", &saveptr)) {
                snprintf(check, sizeof(check), "%s/%s", dir, cmd);
                if (access(check, X_OK) == 0) {
                    ac_log("[pty] found: %s\n", check);
                    found = 1;
                    break;
                }
            }
        }
        if (!found) {
            ac_log("[pty] WARNING: '%s' not found in PATH=%s\n", cmd, path ? path : "(null)");
        }
    }

    // Check /dev/pts mount
    if (access("/dev/pts", F_OK) != 0) {
        ac_log("[pty] WARNING: /dev/pts does not exist — devpts not mounted?\n");
    }

    struct winsize ws = {
        .ws_row = pty->rows,
        .ws_col = pty->cols,
    };

    pid_t pid = forkpty(&pty->master_fd, NULL, NULL, &ws);
    if (pid < 0) {
        ac_log("[pty] forkpty failed: %s (errno=%d)\n", strerror(errno), errno);
        ac_log("[pty]   /dev/pts exists: %s\n", access("/dev/pts", F_OK) == 0 ? "yes" : "NO");
        ac_log("[pty]   /dev/ptmx exists: %s\n", access("/dev/ptmx", F_OK) == 0 ? "yes" : "NO");
        return -1;
    }

    if (pid == 0) {
        // Child process
        setenv("TERM", "xterm-256color", 1);
        setenv("HOME", "/tmp", 1);  // force HOME=/tmp (credentials are here)
        setenv("LANG", "en_US.UTF-8", 1);
        setenv("PATH", "/tmp/.local/bin:/bin:/sbin:/usr/bin:/usr/sbin", 1);
        // SHELL=/bin/bash is critical for Claude Code: its Bash tool
        // spawns the shell from $SHELL (or /bin/sh fallback). busybox ash
        // doesn't support arrays, process substitution, `local -n`, or
        // bash parameter expansion (${var//a/b}) which Claude relies on.
        // We ship real GNU bash in initramfs (see build-and-flash-initramfs.sh)
        // and point SHELL at it here.
        setenv("SHELL", "/bin/bash", 1);
        setenv("USER", "root", 1);
        setenv("LOGNAME", "root", 1);
        setenv("GIT_TERMINAL_PROMPT", "0", 1);
        setenv("CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC", "1", 1);
        // Pin Claude's default model to "sonnet" — Anthropic's CLI resolves
        // that alias to the latest Sonnet family member, currently 4.7.
        // Setting ANTHROPIC_MODEL belt-and-suspenders alongside the same
        // key in /tmp/.claude/settings.json so either resolution path
        // lands on 4.7 instead of whatever the CLI's built-in default is.
        setenv("ANTHROPIC_MODEL", "sonnet", 0);
        // SSL certs for API connections
        setenv("SSL_CERT_FILE", "/etc/pki/tls/certs/ca-bundle.crt", 0);
        setenv("SSL_CERT_DIR", "/etc/ssl/certs", 0);
        setenv("CURL_CA_BUNDLE", "/etc/pki/tls/certs/ca-bundle.crt", 0);
        setenv("NODE_EXTRA_CA_CERTS", "/etc/pki/tls/certs/ca-bundle.crt", 0);
        if (access("/bin/ssh", X_OK) == 0 && access("/tmp/.ssh/config", R_OK) == 0) {
            setenv("GIT_SSH_COMMAND", "/bin/ssh -F /tmp/.ssh/config -o BatchMode=yes", 1);
            setenv("GIT_SSH_VARIANT", "ssh", 1);
        }
        // GitHub PAT (for git operations)
        {
            FILE *gf = fopen("/github-pat", "r");
            if (gf) {
                char pat[256] = {0};
                if (fgets(pat, sizeof(pat), gf)) {
                    pat[strcspn(pat, "\r\n")] = '\0';
                    if (pat[0]) {
                        setenv("GH_TOKEN", pat, 1);
                        setenv("GITHUB_TOKEN", pat, 1);
                        // Derive git user identity from /mnt/config.json so
                        // `git commit` attributes to the actual device owner
                        // rather than being hardcoded. Falls back to a
                        // generic "aesthetic.computer" identity if config is
                        // unreadable (e.g. device booted from a USB that
                        // lost its config partition).
                        char cfg_handle[64] = "";
                        char cfg_email[128] = "";
                        FILE *cfg = fopen("/mnt/config.json", "r");
                        if (cfg) {
                            char line[1024];
                            size_t n = fread(line, 1, sizeof(line) - 1, cfg);
                            line[n] = 0;
                            fclose(cfg);
                            // Cheap JSON field extraction — the config is a
                            // single flat object written by flash-mac / oven.
                            const char *p;
                            if ((p = strstr(line, "\"handle\""))) {
                                p = strchr(p, ':'); if (p) p = strchr(p, '"');
                                if (p) { p++; const char *q = strchr(p, '"');
                                    if (q && q - p < (long)sizeof(cfg_handle)) {
                                        memcpy(cfg_handle, p, q - p);
                                        cfg_handle[q - p] = 0;
                                    } }
                            }
                            if ((p = strstr(line, "\"email\""))) {
                                p = strchr(p, ':'); if (p) p = strchr(p, '"');
                                if (p) { p++; const char *q = strchr(p, '"');
                                    if (q && q - p < (long)sizeof(cfg_email)) {
                                        memcpy(cfg_email, p, q - p);
                                        cfg_email[q - p] = 0;
                                    } }
                            }
                        }
                        const char *git_name  = cfg_handle[0] ? cfg_handle : "ac-native";
                        const char *git_email = cfg_email[0] ? cfg_email : "noreply@aesthetic.computer";
                        // GitHub credential helper uses the handle as the
                        // HTTPS username (GitHub's own rule: any username
                        // paired with a valid PAT authenticates as the PAT's
                        // owner). For @jeffrey that resolves to the admin
                        // `whistlegraph` account naturally.
                        const char *gh_user = cfg_handle[0] ? cfg_handle : "ac-native";
                        mkdir("/tmp/.config", 0755);
                        mkdir("/tmp/.config/git", 0755);
                        FILE *gc = fopen("/tmp/.gitconfig", "w");
                        if (gc) {
                            fprintf(gc, "[user]\n\tname = %s\n\temail = %s\n",
                                    git_name, git_email);
                            fprintf(gc, "[credential \"https://github.com\"]\n\thelper = !f() { echo username=%s; echo password=%s; }; f\n",
                                    gh_user, pat);
                            // Enable `compush` alias — commit all staged + untracked
                            // changes and push origin HEAD in one verb. Matches the
                            // notation in CLAUDE.md ("compush = commit & push").
                            fprintf(gc, "[alias]\n"
                                         "\tcompush = !f() { git add -A && git commit -m \"${1:-compush}\" && git push origin HEAD; }; f\n");
                            fclose(gc);
                        }
                    }
                }
                fclose(gf);
            }
        }
        // Claude directories
        mkdir("/tmp/.claude", 0755);
        mkdir("/tmp/.config", 0755);
        mkdir("/tmp/.local", 0755);
        mkdir("/tmp/.local/bin", 0755);
        // Claude Code settings: bypass permissions, trust /tmp/ac project
        if (access("/tmp/.claude/settings.json", F_OK) != 0) {
            FILE *sf = fopen("/tmp/.claude/settings.json", "w");
            if (sf) {
                // theme:auto skips the first-run theme picker.
                fprintf(sf, "{\n"
                    "  \"permissions\": {\n"
                    "    \"allow\": [\"Bash(*)\", \"Read(*)\", \"Write(*)\", \"Edit(*)\", "
                    "\"Glob(*)\", \"Grep(*)\", \"WebFetch(*)\", \"WebSearch(*)\"]\n"
                    "  },\n"
                    "  \"autoUpdates\": false,\n"
                    "  \"theme\": \"auto\"\n"
                    "}\n");
                fclose(sf);
            }
        }
        // Trust the /tmp/ac project so Claude doesn't ask every time
        mkdir("/tmp/.claude/projects", 0755);
        mkdir("/tmp/.claude/projects/-tmp-ac", 0755);
        if (access("/tmp/.claude/projects/-tmp-ac/settings.json", F_OK) != 0) {
            FILE *pf = fopen("/tmp/.claude/projects/-tmp-ac/settings.json", "w");
            if (pf) {
                fprintf(pf, "{\"isTrusted\": true}\n");
                fclose(pf);
            }
        }
        // Terminal capabilities
        setenv("COLORTERM", "truecolor", 1);

        // Working directory strategy:
        // 1. /mnt/ac-repo (persistent shallow clone of aesthetic-computer,
        //    auto-cloned on WiFi connect or manually by the user) — PREFERRED
        //    so Claude can actually `git commit` real project files
        // 2. /tmp/ac (tmpfs, persists per-session only) — FALLBACK for
        //    when there's no repo yet. Claude can still edit scratch
        //    files here. A placeholder git init makes it look like a
        //    project to Claude Code.
        //
        // We pick the repo clone if it exists AND has a .git directory.
        // Otherwise fall through to /tmp/ac.
        const char *work_dir = "/tmp/ac";
        if (access("/mnt/ac-repo/.git", F_OK) == 0) {
            work_dir = "/mnt/ac-repo";
        }
        // Always make sure /tmp/ac exists as a fallback.
        mkdir("/tmp/ac", 0755);
        chdir(work_dir);
        // Get handle from config (parsed by parent)
        const char *handle = getenv("AC_HANDLE");
        if (!handle || !handle[0]) handle = "user";
        // Ensure CLAUDE.md exists with full project context. Only write
        // to /tmp/ac (the scratch fallback) — the real repo's CLAUDE.md
        // lives in the source tree and shouldn't be clobbered.
        if (access("/tmp/ac/CLAUDE.md", F_OK) != 0) {
            FILE *cm = fopen("/tmp/ac/CLAUDE.md", "w");
            if (cm) {
                fprintf(cm,
                    "# AC Native Device — @%s\n\n"
                    "You are Claude Code running on an Aesthetic Computer (AC) device.\n"
                    "This is a minimal Linux system (custom kernel, initramfs, no package manager).\n\n"
                    "## Environment\n"
                    "- **User**: @%s\n"
                    "- **Working directory**: /mnt/ac-repo (aesthetic-computer repo, if cloned)\n"
                    "  or /tmp/ac (scratch fallback) — you can cd between them\n"
                    "- **Shell**: /bin/bash (real GNU bash — arrays, subst, etc. all work)\n"
                    "- **Home**: /tmp\n"
                    "- **Tools**: bash, sh, curl, git, rg, jq, busybox utilities\n"
                    "- **No sudo** — you are already root\n"
                    "- **No package manager** — binaries are baked into initramfs\n\n"
                    "## Filesystem\n"
                    "- `/mnt` — USB boot drive (FAT32, has config.json and logs)\n"
                    "- `/mnt/ac-repo` — persistent shallow repo clone (GitHub fetch mirror)\n"
                    "- `/mnt/tapes` — MP4 tapes recorded via PrintScreen\n"
                    "- `/tmp` — tmpfs (lost on reboot)\n"
                    "- `/tmp/.ssh` — Tangled SSH key/config, when baked via `ac-os`\n"
                    "- `/bin` — busybox + baked binaries (bash, git, rg, jq, ssh)\n\n"
                    "## Networking\n"
                    "- WiFi auto-connects to saved networks\n"
                    "- `curl` is available for HTTP requests\n"
                    "- `/mnt/ac-repo` fetches from the GitHub mirror\n"
                    "- If `/tmp/.ssh/tangled` exists, `git push origin` mirrors to knot + GitHub\n\n"
                    "## What you can do\n"
                    "- Write and run shell scripts (bash, not busybox)\n"
                    "- Use curl to interact with APIs\n"
                    "- Edit files in /mnt/ac-repo and `git commit` them\n"
                    "- Use git (GitHub PAT is wired up; Tangled push works when the SSH key is baked)\n"
                    "- Read system logs at /mnt/ac-native.log\n",
                    handle, handle);
                fclose(cm);
            }
        }
        // Symlink SCORE.md if the baked version exists
        if (access("/device-score.md", F_OK) == 0 && access("/tmp/ac/SCORE.md", F_OK) != 0) {
            symlink("/device-score.md", "/tmp/ac/SCORE.md");
        }
        // Ensure /tmp/ac is a git repo so Claude Code recognizes it as a
        // project (the real /mnt/ac-repo already is one).
        if (access("/tmp/ac/.git", F_OK) != 0) {
            system("git init -q /tmp/ac 2>/dev/null");
        }

        // Set Claude OAuth token from baked file (/claude-token is a plain text file)
        {
            FILE *tf = fopen("/claude-token", "r");
            if (tf) {
                char token[256] = {0};
                if (fgets(token, sizeof(token), tf)) {
                    token[strcspn(token, "\r\n")] = '\0';
                    if (token[0]) setenv("CLAUDE_CODE_OAUTH_TOKEN", token, 1);
                }
                fclose(tf);
            }
        }
        if (raw) {
            // Headless bridge: the parent parses JSON lines, so nothing it
            // writes may echo back, nothing may gain a carriage return on the
            // way out, and no input line may be cut at the canonical limit.
            struct termios tio;
            if (tcgetattr(STDIN_FILENO, &tio) == 0) {
                cfmakeraw(&tio);
                tcsetattr(STDIN_FILENO, TCSANOW, &tio);
            }
            setenv("TERM", "dumb", 1);
            setenv("NO_COLOR", "1", 1);
        }
        if (cwd && cwd[0]) {
            mkdir(cwd, 0755);
            if (chdir(cwd) != 0)
                fprintf(stderr, "[pty-child] chdir '%s' failed: %s\r\n", cwd, strerror(errno));
        }
        execvp(cmd, argv);
        // exec failed — write error to stderr (flows through PTY to parent)
        int err = errno;
        fprintf(stderr, "\r\n[pty-child] exec '%s' failed: %s (errno=%d)\r\n", cmd, strerror(err), err);
        if (err == ENOENT) {
            fprintf(stderr, "[pty-child] command not found in PATH\r\n");
            // Check common dependencies
            if (access("/bin/sh", X_OK) != 0)
                fprintf(stderr, "[pty-child]   /bin/sh: MISSING\r\n");
            if (access("/bin/bash", X_OK) != 0)
                fprintf(stderr, "[pty-child]   /bin/bash: MISSING\r\n");
            if (access("/bin/node", X_OK) != 0)
                fprintf(stderr, "[pty-child]   /bin/node: MISSING\r\n");
            if (access("/bin/claude", X_OK) != 0)
                fprintf(stderr, "[pty-child]   /bin/claude: MISSING\r\n");
            if (access("/opt/claude-code/cli.js", R_OK) != 0)
                fprintf(stderr, "[pty-child]   /opt/claude-code/cli.js: MISSING\r\n");
        } else if (err == EACCES) {
            fprintf(stderr, "[pty-child] permission denied on '%s'\r\n", cmd);
        }
        _exit(127);
    }

    // Parent
    pty->child_pid = pid;
    pty->alive = 1;

    // Make master non-blocking
    int flags = fcntl(pty->master_fd, F_GETFL, 0);
    fcntl(pty->master_fd, F_SETFL, flags | O_NONBLOCK);

    ac_log("[pty] spawned pid=%d cmd=%s cols=%d rows=%d\n", pid, cmd, cols, rows);
    ac_log_stderr_muted = 1;  // Suppress stderr while PTY child is running
    return 0;
}

int pty_pump(ACPty *pty) {
    if (pty->master_fd < 0) return 0;

    uint8_t buf[4096];
    int total = 0;
    int budget = pty->raw ? PTY_RAW_BUF : 32768; // don't block too long per frame

    for (;;) {
        if (pty->raw && pty->raw_len >= PTY_RAW_BUF) break; // consumer must drain first
        ssize_t n = read(pty->master_fd, buf, sizeof(buf));
        if (n <= 0) break;
        if (pty->raw) {
            int room = PTY_RAW_BUF - pty->raw_len;
            int take = (int)n < room ? (int)n : room;
            memcpy(pty->raw_buf + pty->raw_len, buf, take);
            pty->raw_len += take;
            if (take < (int)n) pty->raw_overflow = 1;
        } else {
            for (ssize_t i = 0; i < n; i++) {
                process_byte(pty, buf[i]);
            }
        }
        total += (int)n;
        if (total > budget) break;
    }

    return total;
}

int pty_next_line(ACPty *pty, char *out, int max) {
    if (!pty->raw || pty->raw_len <= 0 || max <= 1) return -1;
    char *nl = memchr(pty->raw_buf, '\n', pty->raw_len);
    if (!nl) {
        if (pty->raw_len >= PTY_RAW_BUF) {
            // One line longer than the whole buffer: nothing sane to hand out.
            pty->raw_len = 0;
            pty->raw_overflow = 1;
        }
        return -1;
    }
    int len = (int)(nl - pty->raw_buf);
    int copy = len < max - 1 ? len : max - 1;
    memcpy(out, pty->raw_buf, copy);
    out[copy] = '\0';
    int rest = pty->raw_len - (len + 1);
    if (rest > 0) memmove(pty->raw_buf, nl + 1, rest);
    pty->raw_len = rest;
    return copy;
}

int pty_write(ACPty *pty, const char *data, int len) {
    if (pty->master_fd < 0 || !data || len <= 0) return -1;
    // The master is non-blocking and the line discipline's input queue is
    // only a few kilobytes, so one write() can land short. A bridge line (a
    // tool approval echoing a whole file) must arrive intact, so keep going
    // while the child is draining, and give up only when it has stopped.
    int done = 0, waits = 0;
    while (done < len) {
        ssize_t w = write(pty->master_fd, data + done, len - done);
        if (w > 0) { done += (int)w; continue; }
        if (w < 0 && (errno == EAGAIN || errno == EWOULDBLOCK) && waits++ < 5) {
            struct pollfd pfd = { .fd = pty->master_fd, .events = POLLOUT };
            if (poll(&pfd, 1, 200) > 0) continue;
        }
        break;
    }
    if (done < len) ac_log("[pty] short write: %d of %d bytes\n", done, len);
    return done;
}

int pty_resize(ACPty *pty, int cols, int rows) {
    if (cols <= 0 || cols > PTY_MAX_COLS) cols = 80;
    if (rows <= 0 || rows > PTY_MAX_ROWS) rows = 24;

    // Resize the terminal
    struct winsize ws = { .ws_row = rows, .ws_col = cols };
    if (pty->master_fd >= 0) {
        ioctl(pty->master_fd, TIOCSWINSZ, &ws);
    }

    // Expand or shrink grid
    int old_rows = pty->rows;
    int old_cols = pty->cols;
    pty->rows = rows;
    pty->cols = cols;
    pty->scroll_bottom = rows - 1;

    // Clear new cells
    for (int y = 0; y < rows; y++) {
        int start = (y < old_rows) ? old_cols : 0;
        for (int x = start; x < cols; x++) {
            pty->grid[y][x] = (ACPtyCell){' ', PTY_COLOR_DEFAULT_FG, PTY_COLOR_DEFAULT_BG, 0, 1};
        }
    }

    if (pty->cursor_x >= cols) pty->cursor_x = cols - 1;
    if (pty->cursor_y >= rows) pty->cursor_y = rows - 1;
    pty->grid_dirty = 1;

    ac_log("[pty] resized %dx%d -> %dx%d\n", old_cols, old_rows, cols, rows);
    return 0;
}

int pty_check_alive(ACPty *pty) {
    if (!pty->alive) return 0;
    int status;
    pid_t result = waitpid(pty->child_pid, &status, WNOHANG);
    if (result == pty->child_pid) {
        pty->alive = 0;
        ac_log_stderr_muted = 0;  // Restore stderr logging
        if (WIFEXITED(status)) {
            int code = WEXITSTATUS(status);
            pty->exit_code = code;
            if (code == 127) {
                ac_log("[pty] child exited: command not found (exit 127)\n");
            } else if (code == 126) {
                ac_log("[pty] child exited: permission denied (exit 126)\n");
            } else {
                ac_log("[pty] child exited (code=%d)\n", code);
            }
        } else if (WIFSIGNALED(status)) {
            int sig = WTERMSIG(status);
            pty->exit_code = 128 + sig;
            ac_log("[pty] child killed by signal %d (%s)\n", sig,
                   sig == SIGSEGV ? "SIGSEGV" :
                   sig == SIGABRT ? "SIGABRT" :
                   sig == SIGTERM ? "SIGTERM" :
                   sig == SIGKILL ? "SIGKILL" : "other");
        } else {
            pty->exit_code = -1;
            ac_log("[pty] child exited (unknown status=%d)\n", status);
        }
    }
    return pty->alive;
}

void pty_destroy(ACPty *pty) {
    if (pty->child_pid > 0 && pty->alive) {
        kill(pty->child_pid, SIGTERM);
        usleep(100000); // 100ms grace
        kill(pty->child_pid, SIGKILL);
        waitpid(pty->child_pid, NULL, 0);
    }
    if (pty->master_fd >= 0) {
        close(pty->master_fd);
        pty->master_fd = -1;
    }
    pty->alive = 0;
    pty->child_pid = 0;
    ac_log_stderr_muted = 0;  // Restore stderr logging
    ac_log("[pty] destroyed\n");
}
