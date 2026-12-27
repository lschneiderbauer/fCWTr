#include "audio.h"

#include <cerrno>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <memory>
#include <stdexcept>

#ifdef _WIN32
  #include <fcntl.h>
  #include <io.h>
#endif

#define DR_WAV_IMPLEMENTATION
#include "third_party/dr_wav.h"
#define DR_FLAC_IMPLEMENTATION
#include "third_party/dr_flac.h"
#define DR_MP3_IMPLEMENTATION
#include "third_party/dr_mp3.h"

namespace {

struct FileCloser {
  void operator()(FILE *f) const { if (f != stdin) std::fclose(f); }
};
typedef std::unique_ptr<FILE, FileCloser> File;

// Decodes everything. `read(n, buffer)` reads up to n (interleaved) frames.
template <typename Read>
Audio decode(const Read &read, unsigned channels, double sample_rate, int channel) {
  if (channels < 1 || !(sample_rate > 0)) {
    throw std::runtime_error("invalid audio header");
  }
  if (channel > (int)channels) {
    throw std::runtime_error(
      "channel " + std::to_string(channel) + " does not exist, the input has " +
      std::to_string(channels) + " channel(s)"
    );
  }

  Audio audio;
  audio.channels = (int)channels;
  audio.sample_rate = sample_rate;

  const size_t block = 1 << 14;
  std::vector<float> buffer(block * channels);
  size_t n;
  while ((n = (size_t)read(block, buffer.data())) > 0) {
    for (size_t i = 0; i < n; i++) {
      const float *frame = &buffer[i * channels];
      double value = 0;
      if (channel > 0) {
        value = frame[channel - 1];
      } else {
        for (unsigned c = 0; c < channels; c++) value += frame[c];
        value /= channels;
      }
      // a single invalid sample would spoil the whole transform
      if (!std::isfinite(value)) {
        value = 0;
        audio.n_invalid++;
      }
      audio.samples.push_back((float)value);
    }
  }
  return audio;
}

bool starts_with(const std::vector<unsigned char> &data, const char *magic) {
  return data.size() >= 4 && std::memcmp(data.data(), magic, 4) == 0;
}

std::vector<unsigned char> read_all(FILE *f) {
  std::vector<unsigned char> data;
  std::vector<unsigned char> buffer(1 << 16);
  size_t n;
  while ((n = std::fread(buffer.data(), 1, buffer.size(), f)) > 0) {
    data.insert(data.end(), buffer.begin(), buffer.begin() + n);
  }
  if (std::ferror(f)) throw std::runtime_error("read error");
  return data;
}

Audio decode_memory(const std::vector<unsigned char> &data, int channel) {
  if (data.empty()) throw std::runtime_error("the input is empty");

  const bool id3 = data.size() >= 3 && std::memcmp(data.data(), "ID3", 3) == 0;
  const bool mp3_sync = data.size() >= 2 && data[0] == 0xFF && (data[1] & 0xE0) == 0xE0;

  drwav wav;
  if (drwav_init_memory(&wav, data.data(), data.size(), NULL)) {
    std::unique_ptr<drwav, drwav_result (*)(drwav*)> guard(&wav, drwav_uninit);
    return decode(
      [&](size_t n, float *out) { return drwav_read_pcm_frames_f32(&wav, n, out); },
      wav.channels, wav.sampleRate, channel
    );
  }

  // (also inside an Ogg container, or after an ID3 tag)
  if (starts_with(data, "fLaC") || starts_with(data, "OggS") || id3) {
    std::unique_ptr<drflac, void (*)(drflac*)> flac(
      drflac_open_memory(data.data(), data.size(), NULL), drflac_close
    );
    if (flac) {
      return decode(
        [&](size_t n, float *out) { return drflac_read_pcm_frames_f32(flac.get(), n, out); },
        flac->channels, flac->sampleRate, channel
      );
    }
  }

  // (the MP3 decoder would also find "frames" in other kinds of data)
  if (id3 || mp3_sync) {
    drmp3 mp3;
    if (drmp3_init_memory(&mp3, data.data(), data.size(), NULL)) {
      std::unique_ptr<drmp3, void (*)(drmp3*)> guard(&mp3, drmp3_uninit);
      return decode(
        [&](size_t n, float *out) { return drmp3_read_pcm_frames_f32(&mp3, n, out); },
        mp3.channels, mp3.sampleRate, channel
      );
    }
  }

  throw std::runtime_error(
    "unknown audio format (supported: WAV, AIFF, FLAC, MP3).\n"
    "Other formats can be converted on the fly, e.g.:\n"
    "  ffmpeg -i INPUT -f wav - | fcwtr - -o OUTPUT"
  );
}

} // namespace

Audio read_audio(const std::string &path, int channel) {
  File file(path == "-" ? stdin : std::fopen(path.c_str(), "rb"));
  if (!file) throw std::runtime_error(std::strerror(errno));
  #ifdef _WIN32
    if (path == "-") _setmode(_fileno(stdin), _O_BINARY);
  #endif

  // The encoded data is much smaller than what the transform needs, so for
  // simplicity it is kept in memory as a whole.
  const std::vector<unsigned char> data = read_all(file.get());
  Audio audio = decode_memory(data, channel);
  if (audio.samples.empty()) throw std::runtime_error("the input contains no audio samples");
  return audio;
}
