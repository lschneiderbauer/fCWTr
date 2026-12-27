#ifndef FCWTR_AUDIO_H
#define FCWTR_AUDIO_H

#include <cstddef>
#include <string>
#include <vector>

struct Audio {
  std::vector<float> samples; // a single channel
  double sample_rate = 0;
  int channels = 0;           // number of channels of the file
  size_t n_invalid = 0;       // number of NaN/infinite samples (replaced by 0)
};

// Reads a WAV, AIFF, FLAC, or MP3 file ("-": standard input).
// channel: 1, 2, ..., or 0 for the mean of all channels.
// Throws std::runtime_error on failure.
Audio read_audio(const std::string &path, int channel);

#endif
