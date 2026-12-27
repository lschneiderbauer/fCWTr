#include "image.h"
#include "image_tables.h"

#include <algorithm>
#include <cerrno>
#include <cmath>
#include <cstring>
#include <stdexcept>

#define STB_IMAGE_WRITE_IMPLEMENTATION
#define STBI_WRITE_NO_STDIO
#include "third_party/stb_image_write.h"

namespace {

const uint32_t WHITE = 0xFFFFFF, BLACK = 0x000000, GREY = 0x606060;

class Canvas {
public:
  Canvas(int width, int height): w(width), h(height), pixels((size_t)3 * width * height, 0xFF) {}

  void set(int x, int y, uint32_t color) {
    if (x < 0 || y < 0 || x >= w || y >= h) return;
    unsigned char *p = &pixels[((size_t)y * w + x) * 3];
    p[0] = (color >> 16) & 0xFF;
    p[1] = (color >> 8) & 0xFF;
    p[2] = color & 0xFF;
  }
  void fill(int x, int y, int width, int height, uint32_t color) {
    for (int j = y; j < y + height; j++) for (int i = x; i < x + width; i++) set(i, j, color);
  }
  // (x, y): top left corner
  void text(int x, int y, const std::string &s) {
    for (char c : s) {
      if (c < 32 || c > 126) c = '?';
      for (int j = 0; j < FONT_HEIGHT; j++) {
        for (int i = 0; i < FONT_WIDTH; i++) {
          if (FONT[c - 32][j] & (0x80 >> i)) set(x + i, y + j, BLACK);
        }
      }
      x += FONT_WIDTH;
    }
  }

  const int w, h;
  std::vector<unsigned char> pixels;
};

int text_width(const std::string &s) { return (int)s.size() * FONT_WIDTH; }

uint32_t blend_with_white(uint32_t color, double opacity) {
  uint32_t out = 0;
  for (int shift = 0; shift <= 16; shift += 8) {
    const double c = (color >> shift) & 0xFF;
    out |= (uint32_t)std::lround(255 + (c - 255) * opacity) << shift;
  }
  return out;
}

// position 0 ... 1 within a color table
uint32_t table_color(const uint32_t *table, double x) {
  return table[(int)std::lround(std::min(1.0, std::max(0.0, x)) * 255)];
}

std::string format(const char *fmt, double x) {
  char buffer[64];
  std::snprintf(buffer, sizeof buffer, fmt, x == 0 ? 0.0 : x); // (no "-0")
  return buffer;
}

struct Tick {
  double value;
  std::string label;
};

// smallest "nice" step 1, 2, 5, 10, ... that is not smaller than `min_step`
double nice_step(double min_step) {
  const double base = std::pow(10, std::floor(std::log10(min_step)));
  for (double m : {1.0, 2.0, 5.0}) if (m * base >= min_step * (1 - 1e-9)) return m * base;
  return 10 * base;
}

std::vector<double> multiples(double step, double from, double to) {
  std::vector<double> out;
  const double eps = 1e-9 * step;
  for (double i = std::ceil((from - eps) / step); i * step <= to + eps; i++) out.push_back(i * step);
  return out;
}

std::string freq_label(double f) {
  return f >= 1000 ? format("%.6gk", f / 1000) : format("%.6g", f);
}

// time axis: seconds, or (hours and) minutes for long inputs
std::vector<Tick> time_ticks(double duration, int width, std::string &title) {
  const double min_step = duration * 80 / width; // at least 80 pixels
  std::vector<Tick> ticks;

  if (duration < 120) {
    title = "Time [s]";
    for (double t : multiples(nice_step(min_step), 0, duration)) ticks.push_back({t, format("%.6g", t)});
    return ticks;
  }

  const bool hours = duration >= 3600;
  title = hours ? "Time [h:min:s]" : "Time [min:s]";
  double step = 0;
  for (double s : {1, 2, 5, 10, 15, 30, 60, 120, 300, 600, 900, 1800, 3600, 7200, 10800, 21600, 43200}) {
    if (s >= min_step) { step = s; break; }
  }
  if (step == 0) step = 86400 * std::ceil(min_step / 86400);
  for (double t : multiples(step, 0, duration)) {
    const long s = std::lround(t);
    char buffer[64];
    if (hours) {
      std::snprintf(buffer, sizeof buffer, "%ld:%02ld:%02ld", s / 3600, s / 60 % 60, s % 60);
    } else {
      std::snprintf(buffer, sizeof buffer, "%ld:%02ld", s / 60, s % 60);
    }
    ticks.push_back({t, buffer});
  }
  return ticks;
}

// relative vertical position (0: top, 1: bottom) of a frequency; band j
// covers the positions from j / n to (j + 1) / n
double freq_position(const Result &r, double f) {
  const size_t n = r.freqs.size();
  if (n == 1) return 0.5;
  const double top = r.freqs.front(), bottom = r.freqs.back();
  const double x = r.linear ? (top - f) / (top - bottom) : std::log(top / f) / std::log(top / bottom);
  return (x * (n - 1) + 0.5) / n;
}

std::vector<Tick> freq_ticks(const Result &r, int height) {
  const double top = r.freqs.front(), bottom = r.freqs.back();
  std::vector<double> values;
  if (r.freqs.size() == 1) {
    values.push_back(top);
  } else if (r.linear) {
    values = multiples(nice_step((top - bottom) * 40 / height), bottom, top);
  } else {
    // 1, 2, 5, 10, ... if there are at least three of them, otherwise evenly
    // spaced values (narrow frequency range)
    for (double p = std::pow(10, std::floor(std::log10(bottom))); p <= top; p *= 10) {
      for (double m : {1.0, 2.0, 5.0}) {
        if (m * p >= bottom * (1 - 1e-9) && m * p <= top * (1 + 1e-9)) values.push_back(m * p);
      }
    }
    if (values.size() < 3) values = multiples(nice_step((top - bottom) / 5), bottom, top);
  }

  // drop labels that would overlap
  std::vector<Tick> ticks;
  double last = 1e9;
  for (double f : values) {
    const double y = freq_position(r, f) * height;
    if (last - y < FONT_HEIGHT + 3) continue;
    ticks.push_back({f, freq_label(f)});
    last = y;
  }
  return ticks;
}

struct PngOutput {
  FILE *file;
  bool ok;
};

void write_callback(void *context, void *data, int size) {
  PngOutput *out = (PngOutput*)context;
  if (std::fwrite(data, 1, size, out->file) != (size_t)size) out->ok = false;
}

} // namespace

void write_png(FILE *file, const Result &r, const ImageOptions &opt) {
  const int W = opt.width, H = opt.height;
  const size_t n_freq = r.freqs.size(), n_time = r.n_time;

  size_t layer = 0;
  while (r.layers.at(layer) != opt.layer) layer++;
  const float *modulus = r.data.data();
  const float *values = modulus + layer * n_freq * n_time;

  double max_modulus = 0;
  for (size_t i = 0; i < n_freq * n_time; i++) {
    if (modulus[i] > max_modulus) max_modulus = modulus[i]; // (false for NaN)
  }
  const auto opacity = [&](size_t i) {
    return max_modulus > 0 ? std::sqrt(modulus[i] / max_modulus) : 0;
  };

  // color range of the instantaneous frequency: given by the tiles with signal
  double limit = 0;
  if (opt.layer == "inst_freq") {
    for (size_t f = 0; f < n_freq; f++) {
      for (size_t i = f * n_time; i < (f + 1) * n_time; i++) {
        const double deviation = std::fabs(values[i] / r.freqs[f] - 1);
        if (opacity(i) >= 0.1 && deviation > limit) limit = deviation;
      }
    }
    if (limit == 0) limit = 1;
  }

  const auto tile_color = [&](size_t f, size_t t) -> uint32_t {
    const size_t i = f * n_time + t;
    if (std::isnan(modulus[i]) || std::isnan(values[i])) return WHITE;
    if (opt.layer == "modulus") {
      if (!(modulus[i] > 0)) return VIRIDIS[0];
      return table_color(VIRIDIS, 1 + 20 * std::log10(modulus[i] / max_modulus) / opt.db_range);
    }
    if (opt.layer == "inst_freq") {
      const double deviation = values[i] / r.freqs[f] - 1;
      return blend_with_white(table_color(DIVERGING, (deviation / limit + 1) / 2), opacity(i));
    }
    return blend_with_white(table_color(VIRIDIS, 1 - values[i]), opacity(i));
  };

  // --- layout
  std::string time_title, freq_title = "Frequency [Hz]";
  std::vector<Tick> x_ticks, y_ticks, bar_ticks;
  std::string bar_title;
  int left = 0, right = 0, top = 0, bottom = 0;
  const int tick = 5, gap = 4, margin = 10, bar_offset = 20, bar_width = 15;
  if (opt.axes) {
    x_ticks = time_ticks(opt.duration, W, time_title);
    y_ticks = freq_ticks(r, H);
    // (value: relative position, 0: bottom, 1: top)
    if (opt.layer == "modulus") {
      bar_title = "dB";
      for (double db : multiples(nice_step(opt.db_range / 5), -opt.db_range, 0)) {
        bar_ticks.push_back({1 + db / opt.db_range, format("%.6g", db)});
      }
    } else if (opt.layer == "inst_freq") {
      bar_title = "dev. [%]";
      for (double x : multiples(nice_step(limit / 2), -limit, limit)) {
        bar_ticks.push_back({(x / limit + 1) / 2, format("%.3g", 100 * x)});
      }
    } else {
      bar_title = "coherence";
      for (int i = 0; i <= 4; i++) bar_ticks.push_back({i / 4.0, format("%.2f", i / 4.0)});
    }

    int y_labels = 0, bar_labels = 0;
    for (const Tick &t : y_ticks) y_labels = std::max(y_labels, text_width(t.label));
    for (const Tick &t : bar_ticks) bar_labels = std::max(bar_labels, text_width(t.label));
    left = margin + y_labels + gap + tick;
    top = margin + FONT_HEIGHT + 2 * gap;
    bottom = tick + gap + FONT_HEIGHT + gap + FONT_HEIGHT + margin;
    right = bar_offset + std::max(bar_width + tick + gap + bar_labels, text_width(bar_title)) + margin;
  }

  Canvas canvas(left + W + right, top + H + bottom);

  // --- scalogram
  // time step of each pixel column
  std::vector<size_t> column(W);
  for (int x = 0; x < W; x++) {
    column[x] = std::min((size_t)((x + 0.5) / W * opt.duration / r.time_step), n_time - 1);
  }
  for (int y = 0; y < H; y++) {
    // If a pixel covers several bands, show the strongest one, so that no
    // narrow lines are lost.
    const size_t f0 = (size_t)y * n_freq / H;
    const size_t f1 = std::max(f0 + 1, ((size_t)y + 1) * n_freq / H);
    for (int x = 0; x < W; x++) {
      size_t best = f0;
      for (size_t f = f0 + 1; f < f1; f++) {
        const float a = modulus[f * n_time + column[x]], b = modulus[best * n_time + column[x]];
        if (a > b || std::isnan(b)) best = f;
      }
      canvas.set(left + x, top + y, tile_color(best, column[x]));
    }
  }

  // --- axes
  if (opt.axes) {
    canvas.text(margin, margin, freq_title);
    for (const Tick &t : y_ticks) {
      const int y = top + std::min(H - 1, (int)(freq_position(r, t.value) * H));
      canvas.fill(left - tick, y, tick, 1, GREY);
      canvas.text(left - tick - gap - text_width(t.label), y - FONT_HEIGHT / 2, t.label);
    }

    int free_from = 0;
    for (const Tick &t : x_ticks) {
      const int x = left + std::min(W - 1, (int)(t.value / opt.duration * W));
      canvas.fill(x, top + H, 1, tick, GREY);
      const int width = text_width(t.label);
      const int x_text = std::max(0, std::min(x - width / 2, canvas.w - width));
      if (x_text < free_from) continue;
      canvas.text(x_text, top + H + tick + gap, t.label);
      free_from = x_text + width + FONT_WIDTH;
    }
    canvas.text(left + (W - text_width(time_title)) / 2, top + H + tick + 2 * gap + FONT_HEIGHT, time_title);

    // color bar
    const int bar_x = left + W + bar_offset;
    canvas.text(bar_x, margin, bar_title);
    for (int y = 0; y < H; y++) {
      const double value = 1 - (y + 0.5) / H;
      const uint32_t color = opt.layer == "inst_freq" ? table_color(DIVERGING, value) :
        table_color(VIRIDIS, opt.layer == "coherence" ? 1 - value : value);
      canvas.fill(bar_x, top + y, bar_width, 1, color);
    }
    for (const Tick &t : bar_ticks) {
      const int y = top + std::min(H - 1, (int)((1 - t.value) * H));
      canvas.fill(bar_x + bar_width, y, tick, 1, GREY);
      canvas.text(bar_x + bar_width + tick + gap, y - FONT_HEIGHT / 2, t.label);
    }
  }

  PngOutput out = {file, true};
  if (!stbi_write_png_to_func(write_callback, &out, canvas.w, canvas.h, 3, canvas.pixels.data(), 3 * canvas.w)) {
    throw std::runtime_error("could not create the PNG image");
  }
  if (!out.ok) throw std::runtime_error(std::string("write error: ") + std::strerror(errno));
}
