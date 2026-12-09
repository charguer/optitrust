#include <optitrust_models.h>

int main1() {
  __pure();
  int* const a = (int*)malloc(MSIZE2(32, 32 + 1) * sizeof(int));
  const __ghost_fn __ghost_pair_1 =
      __ghost_begin(nested2_group_split,
                    "dim1 := 32, start := 0, stop := 32 + 1, step := 1, split "
                    ":= 32, items := fun (i2: int) (i1: int) -> &a[MINDEX2(32, "
                    "32 + 1, i2, i1)] ~> UninitCell");
  int* const b = (int*)malloc(MSIZE2(32, 32) * sizeof(int));
  for (int i = 0; i < 32; i++) {
    __strict();
    __xwrites("for j in 0..32 -> &a[MINDEX2(32, 32 + 1, i, j)] ~~> i + j");
    for (int j = 0; j < 32; j++) {
      __strict();
      __xwrites("&a[MINDEX2(32, 32 + 1, i, j)] ~~> i + j");
      a[MINDEX2(32, 32 + 1, i, j)] = i + j;
    }
  }
  for (int i = 0; i < 32; i++) {
    __strict();
    __xwrites("for j in 0..32 -> &b[MINDEX2(32, 32, i, j)] ~~> i + j");
    __xreads("for j in 0..32 -> &a[MINDEX2(32, 32 + 1, i, j)] ~~> i + j");
    for (int j = 0; j < 32; j++) {
      __strict();
      __xwrites("&b[MINDEX2(32, 32, i, j)] ~~> i + j");
      __xreads("&a[MINDEX2(32, 32 + 1, i, j)] ~~> i + j");
      b[MINDEX2(32, 32, i, j)] = a[MINDEX2(32, 32 + 1, i, j)];
    }
  }
  __ghost_end(__ghost_pair_1);
  free(a);
  free(b);
  return 0;
}

int main2() {
  int* const a = (int*)malloc(MSIZE2(32 + 10, 32) * sizeof(int));
  const __ghost_fn __ghost_pair_2 =
      __ghost_begin(nested1_group_split,
                    "start := 0, stop := 32 + 10, step := 1, split := 32, "
                    "items := fun (i1: int) -> for i2 in 0..32 -> "
                    "&a[MINDEX2(32 + 10, 32, i2, i1)] ~> UninitCell");
  for (int i = 0; i < 32; i++) {
    for (int j = 0; j < 32; j++) {
      a[MINDEX2(32 + 10, 32, i, j)] = i + j;
    }
  }
  int sum = 0;
  for (int i = 0; i < 32; i++) {
    for (int j = 0; j < 32; j++) {
      sum += a[MINDEX2(32 + 10, 32, i, j)];
    }
  }
  __ghost_end(__ghost_pair_2);
  free(a);
  return 0;
}

int main3() {
  float* const a =
      (float*)malloc(MSIZE3(16 + 2, 32 + 4, 8 + 16) * sizeof(float));
  const __ghost_fn __ghost_pair_5 = __ghost_begin(
      nested3_group_split,
      "dim1 := 16 + 2, dim2 := 32 + 4, start := 0, stop := 8 + 16, step := 1, "
      "split := 8, items := fun (i3: int) (i2: int) (i1: int) -> &a[MINDEX3(16 "
      "+ 2, 32 + 4, 8 + 16, i3, i2, i1)] ~> UninitCell");
  const __ghost_fn __ghost_pair_4 = __ghost_begin(
      nested2_group_split,
      "dim1 := 16 + 2, start := 0, stop := 32 + 4, step := 1, split := 32, "
      "items := fun (i2: int) (i1: int) -> for i3 in 0..8 -> &a[MINDEX3(16 + "
      "2, 32 + 4, 8 + 16, i3, i2, i1)] ~> UninitCell");
  const __ghost_fn __ghost_pair_3 = __ghost_begin(
      nested1_group_split,
      "start := 0, stop := 16 + 2, step := 1, split := 16, items := fun (i1: "
      "int) -> for i2 in 0..32 -> for i3 in 0..8 -> &a[MINDEX3(16 + 2, 32 + 4, "
      "8 + 16, i3, i2, i1)] ~> UninitCell");
  int* const b = (int*)malloc(MSIZE4(64, 16, 32, 8 + 32) * sizeof(int));
  const __ghost_fn __ghost_pair_6 = __ghost_begin(
      nested4_group_split,
      "dim1 := 64, dim2 := 16, dim3 := 32, start := 0, stop := 8 + 32, step := "
      "1, split := 8, items := fun (i4: int) (i3: int) (i2: int) (i1: int) -> "
      "&b[MINDEX4(64, 16, 32, 8 + 32, i4, i3, i2, i1)] ~> UninitCell");
  for (int i = 0; i < 16; i++) {
    for (int j = 0; j < 32; j++) {
      for (int k = 0; k < 8; k++) {
        a[MINDEX3(16 + 2, 32 + 4, 8 + 16, i, j, k)] = (float)i + j + k;
      }
    }
  }
  int sum = 0;
  for (int i = 0; i < 64; i++) {
    for (int j = 0; j < 16; j++) {
      for (int k = 0; k < 32; k++) {
        for (int l = 0; l < 8; l++) {
          b[MINDEX4(64, 16, 32, 8 + 32, i, j, k, l)] = (i + j + k) * l;
        }
      }
    }
  }
  __ghost_end(__ghost_pair_3);
  __ghost_end(__ghost_pair_4);
  __ghost_end(__ghost_pair_5);
  free(a);
  __ghost_end(__ghost_pair_6);
  free(b);
  return 0;
}
