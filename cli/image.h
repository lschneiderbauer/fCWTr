#ifndef FCWTR_IMAGE_H
#define FCWTR_IMAGE_H

#include "output.h"

struct ImageOptions {
  int width = 1000;            // size of the plot itself (without axes) in pixels
  int height = 500;
  bool axes = true;
  std::string layer = "modulus";
  double duration = 0;         // length of the input in seconds
};

// Writes one layer of the result as PNG image.
// - modulus: in dB relative to the maximum, range 80 dB
// - inst_freq: relative deviation from the frequency of the band
// - coherence
// The latter two are faded out where there is little signal.
// Throws std::runtime_error on failure.
void write_png(FILE *file, const Result &result, const ImageOptions &options);

#endif
