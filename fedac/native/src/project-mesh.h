#ifndef AC_PROJECT_MESH_H
#define AC_PROJECT_MESH_H

// One triangle has nine position floats followed by RGB (0..255). Clip the
// world stream to the near plane before the perspective divide. A crossing
// triangle produces at most two triangles. Both GLES and WebGPU consume the
// resulting screen-space positions and monotonic depth.
typedef struct {
  float x, y, z;
} ACViewPoint;

static inline int ac_project_mesh(const float *world, int count, float *out,
                                  int capacity, const float *cam) {
  const float w = cam[0], h = cam[1], focal = cam[2], near_z = cam[3];
  if (count < 0 || capacity < 0 || count > capacity / 2 ||
      !(w > 0 && h > 0 && focal > 0 && near_z > 0))
    return -1;
  int written = 0;
  for (int i = 0; i < count; i++, world += 12) {
    ACViewPoint v[3], poly[4];
    int corners = 0;
    for (int j = 0; j < 3; j++) {
      float x = world[3 * j] - cam[4], y = world[3 * j + 1] - cam[5],
            z = world[3 * j + 2] - cam[6];
      float ahead = x * cam[7] + z * cam[8];
      v[j] =
          (ACViewPoint){x * cam[8] - z * cam[7], y * cam[10] - ahead * cam[9],
                        ahead * cam[10] + y * cam[9]};
    }
    for (int j = 0; j < 3; j++) {
      ACViewPoint p = v[j], q = v[(j + 1) % 3];
      if (p.z >= near_z)
        poly[corners++] = p;
      if ((p.z >= near_z) != (q.z >= near_z)) {
        float t = (near_z - p.z) / (q.z - p.z);
        poly[corners++] =
            (ACViewPoint){p.x + t * (q.x - p.x), p.y + t * (q.y - p.y), near_z};
      }
    }
    if (corners < 3)
      continue;
    int outside = 15, finite = 1;
    for (int j = 0; j < corners; j++) {
      ACViewPoint p = poly[j];
      float sx = w * .5f + p.x * focal / p.z, sy = h * .5f - p.y * focal / p.z;
      poly[j] = (ACViewPoint){sx, sy, 1 - 2 * near_z / p.z};
      finite &= __builtin_isfinite(sx) && __builtin_isfinite(sy) &&
                __builtin_isfinite(p.z);
      outside &=
          (sx < 0) | ((sx >= w) << 1) | ((sy < 0) << 2) | ((sy >= h) << 3);
    }
    if (outside || !finite)
      continue;
    for (int j = 1; j + 1 < corners; j++) {
      const ACViewPoint tri[3] = {poly[0], poly[j], poly[j + 1]};
      for (int k = 0; k < 3; k++) {
        *out++ = tri[k].x;
        *out++ = tri[k].y;
        *out++ = tri[k].z;
      }
      *out++ = world[9];
      *out++ = world[10];
      *out++ = world[11];
      written++;
    }
  }
  return written;
}
#endif
