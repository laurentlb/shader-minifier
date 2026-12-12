#version 400
// Inlining a variable must keep its implicit conversion.
uniform int n;
uniform uint k;
uniform bool c;
uniform float u;
out vec4 O;
float g = 4;
vec3 b = vec3(g / 8, g / 8, 0); // .5, not 0

void main() {
  float a = 4; // inlined as 4.
  float big = 100000; // inlined as 1e5: big*big would overflow with ints
  uint w = 3; // inlined as 3u
  float m = n; // not inlined: m/2 is not n/2
  float t = c ? 1 : 3; // not inlined
  float r = n % 3; // not inlined
  vec2 v = ivec2(n); // not inlined
  float f = float(n); // inlined
  float s = c ? 1. : u; // inlined
  if (u < big * big)
    O = vec4(b, a/8) + vec4(m/2, t/2, r/2, f/2) + vec4(v/2, s, k/w);
}
