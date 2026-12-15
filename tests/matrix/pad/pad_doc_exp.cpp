#include <optitrust_models.h>

int main() {
  __pure();
  int* const a = (int*)malloc(MSIZE2(32, 32 + 1) * sizeof(int));
  const __ghost_fn __ghost_pair_1 =
      __ghost_begin(nested2_group_split,
                    "dim1 := 32, start := 0, stop := 32 + 1, step := 1, split "
                    ":= 32, items := fun (i2: int) (i1: int) -> &a[MINDEX2(32, "
                    "32 + 1, i2, i1)] ~> UninitCell");
  for (int i = 0; i < 32; i++) {
    __strict();
    __xwrites("for j in 0..32 -> &a[MINDEX2(32, 32 + 1, i, j)] ~~> 0");
    for (int j = 0; j < 32; j++) {
      __strict();
      __xwrites("&a[MINDEX2(32, 32 + 1, i, j)] ~~> 0");
      a[MINDEX2(32, 32 + 1, i, j)] = 0;
    }
  }
  __ghost_end(__ghost_pair_1);
  free(a);
  return 0;
}
