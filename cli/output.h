#ifndef FCWTR_OUTPUT_H
#define FCWTR_OUTPUT_H

#include <cstddef>
#include <cstdio>
#include <string>
#include <vector>

struct Result {
  // layers x frequencies x time steps (time varies fastest)
  std::vector<float> data;
  std::vector<std::string> layers;
  std::vector<double> freqs; // Hz, from the highest to the lowest
  size_t n_time = 0;
  double time_step = 0;      // s

  // meta data
  double sigma = 0;
  double input_sample_rate = 0;
  bool linear = false;
  std::string version;
};

// The writers throw std::runtime_error on failure.

// NetCDF, "classic" or "64-bit offset" format
void write_netcdf(FILE *file, const Result &result);

// Just the values, as little-endian 32-bit floats
void write_raw(FILE *file, const Result &result);

#endif
