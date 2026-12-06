// The AC OS native binding and WebAssembly export use the same projection.
#include "../../fedac/native/src/project-mesh.h"

__attribute__((visibility("default"))) int project(const float *world,
                                                   int count, float *screen,
                                                   int capacity,
                                                   const float *camera) {
  return ac_project_mesh(world, count, screen, capacity, camera);
}
