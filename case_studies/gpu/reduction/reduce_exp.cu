
#include <optitrust_gpu_cuda.cuh>

__global__ void __kernel0(float* d_partial_sums, float* d_arr) /*@*/ {
  SharedMemory smem;
  float* const tile = (float*)smem.ptr(sizeof(float) * MSIZE1(256));
  const int __bi0 = blockIdx.x;
  const int __ti0 = threadIdx.x;
  const int __t1 = threadIdx.x;
  const int __ti_f1 = threadIdx.x;
  tile[256 * 0 + __ti0] = 0.f;
  for (int i = 0; i < 2; i++) {
    tile[256 * 0 + __ti0] =
        tile[256 * 0 + __ti0] + d_arr[512 * __bi0 + 2 * __ti0 + i];
  }
  __syncthreads();
  float* const reduce_arr_1 = &tile[256 * 0];
  for (int t = 0; t < 1 << 8; t++) {
  }
  for (int i = 8; i > 0; i--) {
    const int ei = 1 << i - 1;
    const int eii = 1 << i;
    if (__t1 < 1 << i - 1) {
      reduce_arr_1[__t1] = reduce_arr_1[__t1] + (&reduce_arr_1[ei])[__t1];
    } else {
    }
    __syncthreads();
  }
  if (__ti_f1 == 0) {
    float* const out_sum = __treg_ref_s(reduce_arr_1[0]);
    const float sum_temp_2 = *out_sum;
    for (int t = 0; t < 1 << 8; t++) {
    }
    d_partial_sums[__bi0] = sum_temp_2;
  } else {
  }
} /*@*/

float reduce(float* arr, int N) {
  float sum = 0.f;
  float* const d_arr = __gmem_malloc1<float>(N);
  memcpy_host_to_device1(d_arr, arr, N);
  float* const partial_sums = new float[exact_div(N, 512)];
  float* const d_partial_sums = __gmem_malloc1<float>(exact_div(N, 512));
  __kernel0<<<exact_div(N, 512), 256, 256 * sizeof(float)>>>(d_partial_sums,
                                                             d_arr);
  memcpy_device_to_host1(partial_sums, d_partial_sums, exact_div(N, 512));
  gmem_free(d_partial_sums);
  for (int bi = 0; bi < exact_div(N, 512); bi++) {
    sum = partial_sums[bi] + sum;
  }
  delete partial_sums;
  gmem_free(d_arr);
  return sum;
}
