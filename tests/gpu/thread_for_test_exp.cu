
#include <optitrust_gpu_cuda.cuh>

__device__ void basic(int __ctx_sz, int __tid, int* a, int N, int M) {
  const int __i0 = __tid / (exact_div(__ctx_sz, N));
  const int __j0 =
      __tid % (exact_div(__ctx_sz, N)) / (exact_div(__ctx_sz, (N * M)));
  a[MINDEX2(N, M, __i0, __j0)] = 1;
  __syncthreads();
}

__device__ void retile_desyncgroups(int __ctx_sz, int __tid, int* a, int N,
                                    int M) {
  const int __i0 = __tid / (exact_div(__ctx_sz, N));
  const int __j0 =
      __tid % (exact_div(__ctx_sz, N)) / (exact_div(__ctx_sz, (N * M)));
  const int __i1 = __tid / (exact_div(__ctx_sz, (N * M / 32)));
  const int __j1 = __tid % (exact_div(__ctx_sz, (N * M / 32))) /
                   (exact_div(__ctx_sz, (32 * (N * M / 32))));
  a[__i0 * M + __j0] = 1;
  const int va = a[__i1 * 32 + __j1];
  a[__i1 * 32 + __j1] = va + 1;
  __syncthreads();
}

__device__ void sync_required(int __ctx_sz, int __tid, int* a, int N, int M) {
  const int __i0 = __tid / (exact_div(__ctx_sz, N));
  const int __j0 =
      __tid % (exact_div(__ctx_sz, N)) / (exact_div(__ctx_sz, (N * M)));
  const int __i1 = __tid / (exact_div(__ctx_sz, M));
  const int __j1 =
      __tid % (exact_div(__ctx_sz, M)) / (exact_div(__ctx_sz, (N * M)));
  a[MINDEX2(N, M, __i0, __j0)] = 1;
  __syncthreads();
  a[MINDEX2(N, M, __j1, __i1)] = a[MINDEX2(N, M, __j1, __i1)] + 1;
  __syncthreads();
}

__device__ void sync_required_write_after_read(int __ctx_sz, int __tid, int* a,
                                               int N, int M) {
  const int __i0 = __tid / (exact_div(__ctx_sz, N));
  const int __j0 =
      __tid % (exact_div(__ctx_sz, N)) / (exact_div(__ctx_sz, (N * M)));
  const int __i1 = __tid / (exact_div(__ctx_sz, N));
  const int __j1 =
      __tid % (exact_div(__ctx_sz, N)) / (exact_div(__ctx_sz, (N * M)));
  const int __i2 = __tid / (exact_div(__ctx_sz, M));
  const int __j2 =
      __tid % (exact_div(__ctx_sz, M)) / (exact_div(__ctx_sz, (N * M)));
  a[MINDEX2(N, M, __i1, __j1)];
  __syncthreads();
  a[MINDEX2(N, M, __j2, __i2)] = 1 + 1;
  __syncthreads();
}

__device__ void write_test1(int __ctx_sz, int __tid, int* a, int N) {
  const int __i0 = __tid / (exact_div(__ctx_sz, N));
  a[__i0] = 1;
}

__device__ void write_test2(int __ctx_sz, int __tid, int* a, int N) {
  write_test1(__ctx_sz, __tid, a, N);
  __syncthreads();
}

__device__ void read_thread_outer(int __ctx_sz, int __tid, int* a, int* b,
                                  int N) {
  const int __t0 = __tid / (exact_div(__ctx_sz, N));
  a[__t0] = 0;
  for (int i = 0; i < N; i++) {
    const int va = a[__t0];
    const int vb = b[MINDEX1(N, i)];
    a[__t0] = va + vb;
  }
}

__device__ void read_thread_inner(int __ctx_sz, int __tid, int* a, int* b,
                                  int N) {
  const int __t0 = __tid / (exact_div(__ctx_sz, N));
  const int __t0 = __tid / (exact_div(__ctx_sz, N));
  a[MINDEX1(N, __t0)] = 0;
  for (int i = 0; i < N; i++) {
    const int va = a[MINDEX1(N, __t0)];
    const int vb = b[MINDEX1(N, i)];
    a[MINDEX1(N, __t0)] = va + vb;
  }
}
