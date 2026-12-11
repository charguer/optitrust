
#include <optitrust_gpu_cuda.cuh>

__global__ void __kernel0(float* d_b, float* d_a, int H, int W) /*@*/ {
  SharedMemory smem;
  float* const tile = (float*)smem.ptr(sizeof(float) * MSIZE2(32, 33));
  const int __by0 = (512 * blockIdx.x + threadIdx.x) / (16 * W);
  const int __bx0 = blockIdx.x % (exact_div(W, 32));
  const int __y1 = threadIdx.x / 32;
  const int __x1 = threadIdx.x % 32;
  const int __x2 = threadIdx.x / 32;
  const int __y2 = threadIdx.x % 32;
  for (int j = 0; j < 2; j++) {
    tile[1056 * 0 + 528 * j + 33 * __y1 + __x1] =
        d_a[32 * __by0 * W + 16 * j * W + __y1 * W + 32 * __bx0 + __x1];
  }
  __syncthreads();
  for (int j = 0; j < 2; j++) {
    d_b[32 * __bx0 * H + 16 * j * H + __x2 * H + 32 * __by0 + __y2] =
        tile[1056 * 0 + 16 * j + 33 * __y2 + __x2];
  }
} /*@*/

void transpose(float* a, float* b, int W, int H) {
  float* const d_a = __gmem_malloc2<float>(H, W);
  memcpy_host_to_device2(d_a, a, H, W);
  float* const d_b = __gmem_malloc2<float>(W, H);
  __kernel0<<<exact_div(W * H, (32 * 32)), 512, 1056 * sizeof(float)>>>(
      d_b, d_a, H, W);
  memcpy_device_to_host2(b, d_b, W, H);
  gmem_free(d_b);
  gmem_free(d_a);
}
