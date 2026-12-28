#include "simdutf.h"

extern "C" int _hs_text_is_valid_utf8(const char *buf, size_t len) {
  return simdutf::validate_utf8(buf, len);
}

extern "C" int _hs_text_is_valid_utf8_offset(const char *buf, size_t off, size_t len) {
  return simdutf::validate_utf8(buf + off, len);
}
