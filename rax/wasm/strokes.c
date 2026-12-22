// Project one static hitbox mesh. Coordinates stay double until the final
// float buffer so the floor at a HUD pixel boundary agrees with JavaScript.
typedef struct {
  double x, y, z;
} Point;
typedef struct {
  Point a, b;
  double ink;
} Chord;
typedef struct {
  Point eye, right, up, forward;
  double sx, sy, stretch, lens, ox, oy, width, height, near;
} Camera;
typedef struct {
  double x, y, u, v, w;
} End;

static inline double dot(Point p, Point q) {
  return p.x * q.x + p.y * q.y + p.z * q.z;
}

static inline Point view(const Camera *c, Point p) {
  p.x -= c->eye.x;
  p.y -= c->eye.y;
  p.z -= c->eye.z;
  return (Point){dot(p, c->right), dot(p, c->up), dot(p, c->forward)};
}

static inline End project(const Camera *c, Point p, Point q) {
  if (p.z < c->near) {
    double t = (c->near - p.z) / (q.z - p.z);
    p.x += (q.x - p.x) * t;
    p.y += (q.y - p.y) * t;
    p.z = c->near;
  }
  double x = p.x / p.z, y = p.y / p.z;
  double k =
      c->lens ? 1 + (2 / (1 + __builtin_sqrt(1 + x * x + y * y)) - 1) * c->lens
              : 1;
  double sx = x * c->sx, sy = y * c->sy;
  return (End){__builtin_floor((1 + sx * k + c->ox) * (c->width / 2)),
               __builtin_floor((1 - sy * k - c->oy) * (c->height / 2)),
               sx * c->stretch + c->ox, sy * c->stretch + c->oy, 1 / p.z};
}

static inline double color(unsigned channel, double lift, double dim) {
  double ink = (channel & 255) / 255.0;
  return (ink + (1 - ink) * lift) * dim;
}

unsigned strokes(const Camera *c, const Chord *lines, unsigned n, float *out) {
  Point b = {0};
  End q = {0};
  unsigned count = 0;
  for (unsigned i = 0; i < n; ++i) {
    const Chord *s = lines + i;
    int joined =
        i && s->a.x == s[-1].b.x && s->a.y == s[-1].b.y && s->a.z == s[-1].b.z;
    Point a = joined ? b : view(c, s->a);
    b = view(c, s->b);
    if (a.z < c->near && b.z < c->near)
      continue;
    End p = joined && a.z >= c->near ? q : project(c, a, b);
    q = project(c, b, a);
    if ((p.x < 0 && q.x < 0) || (p.x >= c->width && q.x >= c->width) ||
        (p.y < 0 && q.y < 0) || (p.y >= c->height && q.y >= c->height))
      continue;
    double far =
        ((a.z < c->near ? c->near : a.z) + (b.z < c->near ? c->near : b.z)) / 2;
    double near = far > 1.5 ? 1.5 / far : 1;
    double span = far < 1.5 ? 0 : far > 40 ? 1 : (far - 1.5) / 38.5;
    double lift = .45 * near * near, dim = 1 - .58 * __builtin_sqrt(span);
    unsigned ink = (unsigned)s->ink;
    out[0] = p.x;
    out[1] = p.y;
    out[2] = q.x;
    out[3] = q.y;
    out[4] = p.u;
    out[5] = p.v;
    out[6] = q.u;
    out[7] = q.v;
    out[8] = p.w;
    out[9] = q.w;
    out[10] = c->width;
    out[11] = c->height;
    out[12] = color(ink >> 16, lift, dim);
    out[13] = color(ink >> 8, lift, dim);
    out[14] = color(ink, lift, dim);
    out[15] = 0;
    out += 16;
    count++;
  }
  return count;
}
