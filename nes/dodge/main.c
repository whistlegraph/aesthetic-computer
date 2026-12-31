/* DODGE: slide under the falling rocks. D-pad moves, B is faster, A or Start restarts. */
#define P(a) (*(volatile unsigned char *)(a))

extern volatile unsigned char nmi_count;
extern unsigned char scroll_y;
extern unsigned char bg_color;

#define OAM ((unsigned char *)0x0200)
#define MAXROCKS 6
#define PLAYER_Y 204

enum { T_BLANK, T_STAR, T_DIM, T_SHIP_L, T_SHIP_R, T_ROCK, T_DIGIT0 = 6, T_BLAST = 16 };

static const unsigned char palette[32] = {
    0x0F, 0x21, 0x11, 0x30,  0x0F, 0x16, 0x06, 0x30,  0x0F, 0x16, 0x06, 0x30,  0x0F, 0x16, 0x06, 0x30,
    0x0F, 0x30, 0x2C, 0x21,  0x0F, 0x17, 0x27, 0x37,  0x0F, 0x30, 0x30, 0x30,  0x0F, 0x16, 0x28, 0x30
};

/* triangle bass, A minor-ish: timer values for A2 C3 E3 G3 */
static const unsigned int bass[8] = { 506, 506, 427, 338, 506, 506, 284, 338 };

static unsigned int rng = 0xACE1;
static unsigned char rock_x[MAXROCKS], rock_y[MAXROCKS];
static unsigned char player_x, pad, alive, spawn_timer, flash, step_timer, step;
static unsigned int score;
static unsigned char frame_seen;

static unsigned char rnd(void) {
    rng = (rng >> 1) ^ ((rng & 1) ? 0xB400 : 0);
    return (unsigned char)(rng ^ (rng >> 8));
}

static void wait_frame(void) {
    frame_seen = nmi_count;
    while (nmi_count == frame_seen) { }
}

static void read_pad(void) {
    unsigned char i, r = 0;
    P(0x4016) = 1;
    P(0x4016) = 0;
    for (i = 0; i < 8; ++i) r = (r << 1) | (P(0x4016) & 1);
    pad = r;
}

static void ppu_addr(unsigned int a) { P(0x2006) = a >> 8; P(0x2006) = a & 255; }

static void load_palette(void) {
    unsigned char i;
    ppu_addr(0x3F00);
    for (i = 0; i < 32; ++i) P(0x2007) = palette[i];
}

static void build_sky(void) {
    unsigned int i;
    unsigned char r;
    ppu_addr(0x2000);
    for (i = 0; i < 960; ++i) {
        r = rnd();
        P(0x2007) = (r < 5) ? T_STAR : (r < 10) ? T_DIM : T_BLANK;
    }
    for (i = 0; i < 64; ++i) P(0x2007) = 0;
}

static void blip(unsigned char timer) {
    P(0x4000) = 0x9A; P(0x4001) = 0x00; P(0x4002) = timer; P(0x4003) = 0x00;
}

static void crash(void) {
    P(0x400C) = 0x05; P(0x400E) = 0x0C; P(0x400F) = 0x40;
    P(0x4015) = 0x0B;           /* silence triangle */
}

static void reset_game(void) {
    unsigned char i;
    for (i = 0; i < MAXROCKS; ++i) rock_y[i] = 255;
    player_x = 120; score = 0; alive = 1; spawn_timer = 30; flash = 0;
    rng ^= nmi_count;
    if (!rng) rng = 0xACE1;
    P(0x4015) = 0x0F;
    P(0x4008) = 0xFF;
}

static void sprite(unsigned char slot, unsigned char x, unsigned char y, unsigned char tile, unsigned char attr) {
    unsigned char *o = OAM + slot * 4;
    o[0] = y; o[1] = tile; o[2] = attr; o[3] = x;
}

static void update(void) {
    unsigned char i, speed, interval;
    read_pad();

    if (!alive) {
        if (flash) --flash;
        if (pad & 0x90) reset_game();
        return;
    }

    if (pad & 0x02) { player_x = (player_x > 3) ? player_x - ((pad & 0x40) ? 4 : 3) : 0; }
    if (pad & 0x01) { player_x = (player_x < 237) ? player_x + ((pad & 0x40) ? 4 : 3) : 240; }
    if (player_x > 240) player_x = 240;

    speed = 1 + (score / 12);
    if (speed > 4) speed = 4;
    interval = (score < 40) ? 42 - score : 8 + (unsigned char)(rnd() & 3);

    if (spawn_timer) --spawn_timer;
    else {
        for (i = 0; i < MAXROCKS; ++i) {
            if (rock_y[i] == 255) { rock_x[i] = rnd() % 240; rock_y[i] = 0; break; }
        }
        spawn_timer = interval + (rnd() & 7);
    }

    for (i = 0; i < MAXROCKS; ++i) {
        if (rock_y[i] == 255) continue;
        rock_y[i] += speed;
        if (rock_y[i] > 236) {
            rock_y[i] = 255;
            if (score < 999) ++score;
            blip(0x50 - (score & 7) * 4);
            continue;
        }
        if (rock_y[i] + 8 > PLAYER_Y + 2 && rock_y[i] < PLAYER_Y + 8 &&
            rock_x[i] + 7 > player_x + 2 && rock_x[i] < player_x + 14) {
            alive = 0; flash = 20; crash();
        }
    }

    if (++step_timer >= 12) {
        step_timer = 0;
        P(0x400A) = bass[step & 7] & 255;
        P(0x400B) = bass[step & 7] >> 8;
        step = (step + 1) & 7;
    }
    if ((nmi_count & 1) == 0) scroll_y = scroll_y ? scroll_y - 1 : 239;
}

static void draw(void) {
    unsigned char i, slot = 0, ship_attr;
    unsigned int s = score;
    unsigned char d2 = s / 100, d1 = (s / 10) % 10, d0 = s % 10;

    for (i = 0; i < MAXROCKS; ++i) {
        if (rock_y[i] == 255) sprite(slot++, 0, 255, 0, 0);
        else sprite(slot++, rock_x[i], rock_y[i], T_ROCK, 1);
    }
    if (alive) {
        sprite(slot++, player_x, PLAYER_Y, T_SHIP_L, 0);
        sprite(slot++, player_x + 8, PLAYER_Y, T_SHIP_R, 0);
    } else {
        ship_attr = 3;
        sprite(slot++, player_x, PLAYER_Y, T_BLAST, ship_attr);
        sprite(slot++, player_x + 8, PLAYER_Y, T_BLAST, ship_attr | 0x40);
    }
    sprite(slot++, 8,  10, T_DIGIT0 + d2, 2);
    sprite(slot++, 16, 10, T_DIGIT0 + d1, 2);
    sprite(slot++, 24, 10, T_DIGIT0 + d0, 2);
    while (slot < 64) sprite(slot++, 0, 255, 0, 0);
    bg_color = (flash > 0 && (flash & 2)) ? 0x06 : 0x0F;
}

void main(void) {
    build_sky();
    load_palette();
    reset_game();
    P(0x2000) = 0x80;
    P(0x2001) = 0x1E;
    for (;;) {
        wait_frame();
        draw();      /* only OAM and palette, early in vblank */
        update();
    }
}
