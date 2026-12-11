#include <cstdio>

__global__ void add(int n, float *x, float *y)
{
    int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i < n) y[i] = x[i] + y[i];
    __syncthreads();
}

int main() {
    float *x;
    size_t n = 1 << 20;
    cudaMallocManaged(&x, n * sizeof(float));
    add<<<256, 256>>>(n, x, x);
    float4 v = make_float4(0, 0, 0, 0);
    return 0;
}
