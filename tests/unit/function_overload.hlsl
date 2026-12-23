float add(float x, float y) { return x + y; }
float add(float2 x, float2 y) { return dot(x, y); }
uint multiply(uint x, uint y) { return x * y; }
float square(float x) { return x * x; }

float4 main(float x : TEXCOORD0) : SV_Target {
    return add(x, 5) + add(x.xx, x.xx) + multiply(3u, 4u) + square(x);
}
