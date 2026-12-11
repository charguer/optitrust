#include <optitrust_models.h>

int main() {
  __pure();
  int* const a = (int*) malloc(MSIZE2(32, 32) * sizeof(int));
  for (int i = 0; i < 32; i++) {
  __strict();
  __xwrites("for j in 0..32 -> &a[MINDEX2(32, 32, i, j)] ~~> 0");
    for (int j = 0; j < 32; j++) {
      __strict();
      __xwrites("&a[MINDEX2(32, 32, i, j)] ~~> 0");
      a[MINDEX2(32, 32, i, j)] = 0;
    }
  }

  free(a);
  return 0;
}
