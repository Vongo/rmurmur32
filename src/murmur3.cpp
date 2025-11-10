#include <Rcpp.h>
#include <stdint.h> // For uint32_t, uint8_t
#include <string.h> // For memcpy

//-----------------------------------------------------------------------------
// MurmurHash3 was written by Austin Appleby, and is placed in the public
// domain. The author hereby disclaims copyright to this source code.

// Internal helper function for 32-bit left rotation
inline uint32_t rotl32 ( uint32_t x, int8_t r ) {
  return (x << r) | (x >> (32 - r));
}

//-----------------------------------------------------------------------------
// Core 32-bit MurmurHash3 algorithm
inline uint32_t murmur3_core(const void * key, int len, uint32_t seed) {
  const uint8_t * data = (const uint8_t*)key;
  const int nblocks = len / 4;

  uint32_t h1 = seed;

  const uint32_t c1 = 0xcc9e2d51;
  const uint32_t c2 = 0x1b873593;

  // body
  const uint8_t * blocks = data;

  for(int i = 0; i < nblocks; i++) {
    uint32_t k1;
    // Use memcpy for safe, unaligned, little-endian reads
    memcpy(&k1, blocks + i * 4, 4);

    k1 *= c1;
    k1 = rotl32(k1,15);
    k1 *= c2;
    
    h1 ^= k1;
    h1 = rotl32(h1,13); 
    h1 = h1*5+0xe6546b64;
  }

  // tail
  const uint8_t * tail = (const uint8_t*)(data + nblocks*4);

  uint32_t k1 = 0;

  switch(len & 3) { // len % 4
    case 3: k1 ^= tail[2] << 16;
    case 2: k1 ^= tail[1] << 8;
    case 1: k1 ^= tail[0];
            k1 *= c1; k1 = rotl32(k1,15); k1 *= c2; h1 ^= k1;
  };

  // finalization
  h1 ^= len;
  h1 ^= h1 >> 16;
  h1 *= 0x85ebca6b;
  h1 ^= h1 >> 13;
  h1 *= 0xc2b2ae35;
  h1 ^= h1 >> 16;

  return h1;
}

//-----------------------------------------------------------------------------
// Exported R-facing function for CharacterVector (vectorized)
//
// [[Rcpp::export]]
Rcpp::IntegerVector murmur3_vec_string_signed(Rcpp::CharacterVector x, uint32_t seed = 0) {
  int n = x.size();
  Rcpp::IntegerVector out(n);

  for(int i = 0; i < n; i++) {
    if (x[i] == NA_STRING) {
      out[i] = NA_INTEGER;
      continue;
    }
    std::string str = Rcpp::as<std::string>(x[i]);
    uint32_t hash_unsigned = murmur3_core(str.c_str(), str.length(), seed);
    out[i] = static_cast<int32_t>(hash_unsigned);
  }

  return out;
}

//-----------------------------------------------------------------------------
// Exported R-facing function for a single RawVector
//
// [[Rcpp::export]]
int murmur3_raw_signed(Rcpp::RawVector x, uint32_t seed = 0) {
  uint32_t hash_unsigned = murmur3_core(x.begin(), x.size(), seed);
  return static_cast<int32_t>(hash_unsigned);
}

