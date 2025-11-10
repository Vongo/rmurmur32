#' Calculate the 32-bit MurmurHash3 (Signed)
#'
#' This function computes the 32-bit signed MurmurHash3 for various R objects.
#' It provides a vectorized implementation for character vectors.
#'
#' @param x A character vector, a raw vector, or a list of raw vectors.
#' @param seed A 32-bit unsigned integer seed.
#' @return An integer vector of 32-bit signed hash values.
#' @details
#' The MurmurHash3 algorithm is a non-cryptographic hash function. It is
#' designed to be fast and simple, while also providing a good distribution of
#' hash values. It is suitable for use in hash tables, caching, indexing, and
#' a variety of other applications.
#'
#' The MurmurHash3 algorithm was created by Austin Appleby and placed in the
#' public domain. The author hereby disclaims copyright to this source code.
#'
#' The algorithm is designed to be fast and simple. It is suitable for use in
#' hash tables, caching, indexing, and a variety of other applications.
#' However, it is not cryptographically secure. It is *not* suitable for any
#' security-sensitive applications.
#'
#' The algorithm is also not suitable for cryptographic use.
#'
#' @references
#' \url{https://github.com/aappleby/smhasher/wiki/MurmurHash3}
#'
#' @export
#' @examples
#' keys <- c("hello", "world", "murmur3", NA)
#' murmur3_32_signed(keys, seed = 123)
#' 
#' raw_key <- charToRaw("hello")
#' murmur3_32_signed(raw_key, seed = 123)
#'
murmur3_32_signed <- function(x, seed = 0) {
  seed <- as.integer(seed[1])
  if (is.na(seed)) {
    stop("seed must be a non-NA integer.")
  }

  if (is.character(x)) {
    murmur3_vec_string_signed(x, seed)
  } else if (is.raw(x)) {
    murmur3_raw_signed(x, seed)
  } else if (is.list(x)) {
    sapply(x, murmur3_raw_signed, seed = seed)
  } else {
    stop("Input 'x' must be a character vector, a raw vector, or a list of raw vectors.")
  }
}
