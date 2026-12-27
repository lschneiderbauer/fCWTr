// fcwtr: command line interface to the fast continuous wavelet transform

#include "audio.h"
#include "image.h"
#include "output.h"
#include "../src/fcwt.h"
#include "../src/scalogram.h"

#include <cerrno>
#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <getopt.h>
#include <memory>
#include <string>
#include <thread>

#ifdef _WIN32
  #include <fcntl.h>
  #include <io.h>
  #define isatty _isatty
  #define fileno _fileno
#else
  #include <unistd.h>
#endif

#ifndef FCWTR_VERSION
  #define FCWTR_VERSION "unknown"
#endif

namespace fs = std::filesystem;

namespace {

const char *HELP =
"Usage: fcwtr [OPTION]... INPUT\n"
"Continuous wavelet transform (scalogram) of an audio file.\n"
"\n"
"INPUT is a WAV, AIFF, FLAC, or MP3 file, or - for standard input.\n"
"\n"
"Output:\n"
"  -o, --output FILE      output file, or - for standard output\n"
"                         (default: name of INPUT with the extension .nc,\n"
"                         in the current directory)\n"
"  -f, --format FORMAT    nc (NetCDF), raw (32-bit floats, no header),\n"
"                         or png (picture)\n"
"                         (default: from the extension of FILE, otherwise nc)\n"
"      --rate HZ          time steps per second (default: 100)\n"
"      --phase            also compute instantaneous frequency and coherence\n"
"\n"
"Pictures (png):\n"
"      --width N          width of the plot in pixels (default: 1000)\n"
"      --height N         height of the plot in pixels (default: 500)\n"
"      --layer LAYER      modulus (in dB), inst_freq, or coherence\n"
"                         (default: modulus)\n"
"      --db-range DB      range of the color scale of the modulus: everything that\n"
"                         is DB or more below the maximum gets the same color\n"
"                         (default: 40)\n"
"      --no-axes          only the plot, without axes and color bar\n"
"\n"
"Transform:\n"
"      --sigma X          wavelet width: larger values give a better frequency\n"
"                         and a worse time resolution (default: 8)\n"
"      --freq-begin HZ    lowest frequency (default: 20)\n"
"      --freq-end HZ      highest frequency (default: half the sample rate)\n"
"      --bands N          number of frequency bands (default: 3 per frequency\n"
"                         resolution, depends on sigma)\n"
"      --scale SCALE      spacing of the bands: log or linear (default: log)\n"
"      --channel N        use channel N = 1, 2, ... (default: mix all channels)\n"
"\n"
"Other:\n"
"      --threads N        number of threads (default: all cores)\n"
"      --batch-size N     samples processed at once; limits the memory needed\n"
"                         for long inputs (default: automatic)\n"
"  -q, --quiet            only print errors\n"
"  -h, --help             print this help\n"
"  -V, --version          print the version\n"
"\n"
"HZ values may have the suffix k, e.g. 8k = 8000.\n"
"\n"
"Examples:\n"
"  fcwtr song.wav\n"
"  fcwtr song.wav -o song.png\n"
"  fcwtr song.flac -o song.nc --sigma 30 --freq-begin 50 --freq-end 8k\n"
"  ffmpeg -i video.mp4 -f wav - | fcwtr - -o audio.nc\n";

// wrong usage (exit status 2), in contrast to other errors (exit status 1)
struct UsageError : std::runtime_error {
  using std::runtime_error::runtime_error;
};

struct Options {
  std::string input;
  std::string output;
  std::string format;
  double sigma = 8;
  double freq_begin = 20;
  double freq_end = 0;    // 0: Nyquist frequency
  int bands = 0;          // 0: automatic
  double rate = 0;        // 0: automatic
  bool linear = false;
  bool phase = false;
  int channel = 0;        // 0: mix
  int threads = 0;        // 0: automatic
  size_t batch_size = 0;  // 0: automatic
  bool quiet = false;
  ImageOptions image;
  bool db_range_given = false;
  std::string image_option; // name of an option that needs PNG output, if given
};

std::string format_number(double x) {
  char buffer[32];
  std::snprintf(buffer, sizeof buffer, "%.10g", x);
  return buffer;
}

double parse_positive(const std::string &option, const char *text, bool allow_k) {
  char *end;
  errno = 0;
  double value = std::strtod(text, &end);
  if (allow_k && end != text && *end == 'k') {
    value *= 1000;
    end++;
  }
  if (end == text || *end != '\0' || errno != 0 || !std::isfinite(value) || !(value > 0)) {
    throw UsageError("--" + option + ": expected a positive number, not '" + text + "'");
  }
  return value;
}

int parse_count(const std::string &option, const char *text, int max) {
  char *end;
  errno = 0;
  const long value = std::strtol(text, &end, 10);
  if (end == text || *end != '\0' || errno != 0 || value < 1 || value > max) {
    throw UsageError(
      "--" + option + ": expected an integer between 1 and " + std::to_string(max) +
      ", not '" + text + "'"
    );
  }
  return (int)value;
}

// Returns false if there is nothing left to do (--help, --version).
bool parse_options(int argc, char **argv, Options &opt) {
  enum {
    SIGMA = 1000, FREQ_BEGIN, FREQ_END, BANDS, RATE, SCALE, PHASE, CHANNEL, THREADS, BATCH_SIZE,
    WIDTH, HEIGHT, LAYER, DB_RANGE, NO_AXES
  };
  static const option long_options[] = {
    {"output",     required_argument, NULL, 'o'},
    {"format",     required_argument, NULL, 'f'},
    {"rate",       required_argument, NULL, RATE},
    {"phase",      no_argument,       NULL, PHASE},
    {"sigma",      required_argument, NULL, SIGMA},
    {"freq-begin", required_argument, NULL, FREQ_BEGIN},
    {"freq-end",   required_argument, NULL, FREQ_END},
    {"bands",      required_argument, NULL, BANDS},
    {"scale",      required_argument, NULL, SCALE},
    {"channel",    required_argument, NULL, CHANNEL},
    {"threads",    required_argument, NULL, THREADS},
    {"batch-size", required_argument, NULL, BATCH_SIZE},
    {"width",      required_argument, NULL, WIDTH},
    {"height",     required_argument, NULL, HEIGHT},
    {"layer",      required_argument, NULL, LAYER},
    {"db-range",   required_argument, NULL, DB_RANGE},
    {"no-axes",    no_argument,       NULL, NO_AXES},
    {"quiet",      no_argument,       NULL, 'q'},
    {"help",       no_argument,       NULL, 'h'},
    {"version",    no_argument,       NULL, 'V'},
    {NULL, 0, NULL, 0}
  };

  int c;
  while ((c = getopt_long(argc, argv, "o:f:qhV", long_options, NULL)) != -1) {
    switch (c) {
      case 'o': opt.output = optarg; break;
      case 'f':
        opt.format = optarg;
        if (opt.format != "nc" && opt.format != "raw" && opt.format != "png") {
          throw UsageError("--format: expected nc, raw, or png, not '" + opt.format + "'");
        }
        break;
      case SIGMA:      opt.sigma = parse_positive("sigma", optarg, false); break;
      case FREQ_BEGIN: opt.freq_begin = parse_positive("freq-begin", optarg, true); break;
      case FREQ_END:   opt.freq_end = parse_positive("freq-end", optarg, true); break;
      case RATE:       opt.rate = parse_positive("rate", optarg, true); break;
      case BANDS:      opt.bands = parse_count("bands", optarg, 1000000); break;
      case SCALE: {
        const std::string scale = optarg;
        if (scale != "log" && scale != "linear") {
          throw UsageError("--scale: expected log or linear, not '" + scale + "'");
        }
        opt.linear = (scale == "linear");
        break;
      }
      case PHASE:      opt.phase = true; break;
      case CHANNEL:    opt.channel = parse_count("channel", optarg, 65535); break;
      case THREADS:    opt.threads = parse_count("threads", optarg, 1024); break;
      case BATCH_SIZE: opt.batch_size = parse_count("batch-size", optarg, FCWT_MAX_SIZE); break;
      case WIDTH:
        opt.image.width = parse_count("width", optarg, 20000);
        opt.image_option = "--width";
        break;
      case HEIGHT:
        opt.image.height = parse_count("height", optarg, 20000);
        opt.image_option = "--height";
        break;
      case LAYER:
        opt.image.layer = optarg;
        opt.image_option = "--layer";
        if (opt.image.layer != "modulus" && opt.image.layer != "inst_freq" && opt.image.layer != "coherence") {
          throw UsageError("--layer: expected modulus, inst_freq, or coherence, not '" + opt.image.layer + "'");
        }
        break;
      case DB_RANGE:
        opt.image.db_range = parse_positive("db-range", optarg, false);
        opt.image_option = "--db-range";
        opt.db_range_given = true;
        break;
      case NO_AXES:
        opt.image.axes = false;
        opt.image_option = "--no-axes";
        break;
      case 'q': opt.quiet = true; break;
      case 'h': std::fputs(HELP, stdout); return false;
      case 'V':
        std::puts(
          "fcwtr " FCWTR_VERSION "\n"
          "License GPLv3+. Based on fCWT by Lukas P.A. Arts and Egon L. van den Broek.\n"
          "https://github.com/lschneiderbauer/fCWTr"
        );
        return false;
      default: throw UsageError(""); // (getopt already printed a message)
    }
  }

  if (optind >= argc) throw UsageError("no input file given");
  if (optind + 1 < argc) throw UsageError(std::string("unexpected argument '") + argv[optind + 1] + "'");
  opt.input = argv[optind];
  return true;
}

// Determines name and format of the output, and detects problems with it
// before the (possibly long) computation starts.
void prepare_output(Options &opt) {
  const bool derived = opt.output.empty();
  if (derived) {
    if (opt.input == "-") throw UsageError("reading from standard input requires -o");
    if (opt.format.empty()) opt.format = "nc";
    opt.output = fs::path(opt.input).stem().string() + "." + opt.format;
  } else if (opt.format.empty()) {
    const std::string ext = opt.output == "-" ? "" : fs::path(opt.output).extension().string();
    if (ext == ".nc" || ext == "") {
      opt.format = "nc";
    } else if (ext == ".raw") {
      opt.format = "raw";
    } else if (ext == ".png") {
      opt.format = "png";
    } else {
      throw UsageError("unknown output extension '" + ext + "', use .nc, .raw, .png, or --format");
    }
  }

  if (opt.format == "png") {
    if (opt.rate > 0) throw UsageError("--rate has no effect on pictures, use --width");
    if (opt.db_range_given && opt.image.layer != "modulus") {
      throw UsageError("--db-range is only available for the layer modulus");
    }
    opt.phase = opt.image.layer != "modulus";
  } else if (!opt.image_option.empty()) {
    throw UsageError(opt.image_option + " only affects pictures, it cannot be used with the format " + opt.format);
  }

  if (opt.output == "-") {
    if (isatty(fileno(stdout))) {
      throw UsageError("not writing binary data to a terminal, redirect the output or use -o FILE");
    }
    return;
  }

  std::error_code ec;
  if (fs::is_directory(opt.output, ec)) {
    throw std::runtime_error(opt.output + ": is a directory");
  }
  if (fs::exists(opt.output, ec)) {
    if (derived) {
      throw std::runtime_error(opt.output + " already exists, use -o " + opt.output + " to overwrite it");
    }
    if (opt.input != "-" && fs::equivalent(opt.input, opt.output, ec)) {
      throw std::runtime_error(opt.output + ": input and output are the same file");
    }
  }
  const fs::path dir = fs::path(opt.output).parent_path();
  if (!dir.empty() && !fs::is_directory(dir, ec)) {
    throw std::runtime_error(dir.string() + ": no such directory");
  }
}

void write_result(const Options &opt, const Result &result) {
  const auto write = [&](FILE *file) {
    if (opt.format == "png") {
      write_png(file, result, opt.image);
    } else if (opt.format == "raw") {
      write_raw(file, result);
    } else {
      write_netcdf(file, result);
    }
    if (std::fflush(file) != 0) {
      throw std::runtime_error(std::string("write error: ") + std::strerror(errno));
    }
  };

  if (opt.output == "-") {
    #ifdef _WIN32
      _setmode(_fileno(stdout), _O_BINARY);
    #endif
    write(stdout);
    return;
  }

  // Write to a temporary file first, so that there never is an incomplete
  // output file. (Not for special files such as /dev/null, and links.)
  std::error_code ec;
  const fs::file_status status = fs::symlink_status(opt.output, ec);
  const bool direct = fs::exists(status) && !fs::is_regular_file(status);
  const std::string path = direct ? opt.output : opt.output + ".part";

  FILE *file = std::fopen(path.c_str(), "wb");
  if (!file) throw std::runtime_error(path + ": " + std::strerror(errno));
  try {
    write(file);
  } catch (const std::exception &e) {
    std::fclose(file);
    if (!direct) fs::remove(path, ec);
    throw std::runtime_error(opt.output + ": " + e.what());
  }
  if (std::fclose(file) != 0) {
    throw std::runtime_error(opt.output + ": " + std::strerror(errno));
  }
  if (!direct) fs::rename(path, opt.output);
}

BatchPlan make_plan(const Options &opt, size_t n, const ScalogramParams &params) {
  if (opt.batch_size > 0) {
    const BatchPlan plan = scalogram_batch_plan(n, params, opt.batch_size);
    if (plan.n_batches < 1) {
      throw std::runtime_error(
        "--batch-size is too small for this lowest frequency, it must be larger than " +
        std::to_string(2 * plan.overlap + params.window_size)
      );
    }
    return plan;
  }

  // Start with a size that needs less than 400 MB, and increase it if the
  // batches would mostly consist of overlap (for low frequencies).
  for (size_t size = (size_t)1 << 23; ; size *= 2) {
    const BatchPlan plan = scalogram_batch_plan(n, params, size);
    const bool efficient = plan.n_batches > 0 && 2.0 * plan.overlap <= 0.3 * plan.batch_size;
    if (efficient) return plan;
    if (size >= (size_t)FCWT_MAX_SIZE) {
      if (plan.n_batches > 0) return plan;
      throw std::runtime_error("--freq-begin is too low for an input of this length");
    }
  }
}

void run(Options &opt) {
  prepare_output(opt);

  Audio audio;
  try {
    audio = read_audio(opt.input, opt.channel);
  } catch (const std::runtime_error &e) {
    throw std::runtime_error((opt.input == "-" ? "standard input" : opt.input) + ": " + e.what());
  }
  const size_t n = audio.samples.size();
  const double rate_in = audio.sample_rate;
  const double nyquist = rate_in / 2;

  if (audio.n_invalid > 0 && !opt.quiet) {
    std::fprintf(stderr, "fcwtr: warning: %zu invalid samples (NaN or infinite) replaced by 0\n",
                 audio.n_invalid);
  }

  if (opt.freq_end == 0) opt.freq_end = nyquist;
  if (opt.freq_end > nyquist) {
    throw std::runtime_error("--freq-end must be at most half the sample rate, " + format_number(nyquist) + " Hz");
  }
  if (opt.freq_begin >= opt.freq_end) {
    throw std::runtime_error("--freq-begin must be lower than --freq-end");
  }
  if (opt.rate == 0) opt.rate = std::min(100.0, rate_in);
  if (opt.rate > rate_in) {
    throw std::runtime_error("--rate must be at most the sample rate, " + format_number(rate_in) + " Hz");
  }

  ScalogramParams params;
  params.fs = rate_in;
  params.f0 = opt.freq_begin;
  params.f1 = opt.freq_end;
  params.sigma = opt.sigma;
  // (a small tolerance, since e.g. 44100 / 0.1 might be slightly too low.
  // Windows longer than the input make no difference.)
  params.window_size = (int)std::min(std::floor(rate_in / opt.rate * (1 + 1e-12)), 1e9);
  if (opt.format == "png") {
    // one time step per pixel (or slightly more)
    const size_t width = opt.image.width;
    params.window_size = (int)std::min((n + width - 1) / width, (size_t)1000000000);
    opt.image.duration = n / rate_in;
  }
  #ifdef SINGLE_THREAD
    params.nthreads = 1;
  #else
    params.nthreads = opt.threads > 0 ? opt.threads : std::max(1u, std::thread::hardware_concurrency());
  #endif
  params.linear = opt.linear;
  params.phase = opt.phase;
  params.rm_coi = true;
  params.missing = std::nan("");
  if (opt.bands > 0) {
    params.fn = opt.bands;
  } else {
    // three bands per (relative) frequency resolution 2 / (pi * sigma)
    const double bands =
      3 * std::ceil(std::log(opt.freq_end / opt.freq_begin) / std::log1p(2 / (M_PI * opt.sigma)));
    if (bands > 1000000) throw std::runtime_error("--sigma is too large, or set --bands");
    params.fn = (int)bands;
  }

  const BatchPlan plan = make_plan(opt, n, params);

  Result result;
  result.n_time = scalogram_dim_time(n, params.window_size);
  result.time_step = params.window_size / rate_in;
  result.sigma = opt.sigma;
  result.input_sample_rate = rate_in;
  result.linear = opt.linear;
  result.version = FCWTR_VERSION;
  result.layers = {"modulus"};
  if (opt.phase) {
    result.layers.push_back("inst_freq");
    result.layers.push_back("coherence");
  }
  for (int f = 0; f < params.fn; f++) result.freqs.push_back(scalogram_band_freq(params, f));

  if (!opt.quiet) {
    std::fprintf(
      stderr, "%.2f s at %g Hz, %d channel(s) -> %d bands (%g - %g Hz) x %zu time steps (%g Hz)%s\n",
      n / rate_in, rate_in, audio.channels, params.fn, opt.freq_begin, opt.freq_end,
      result.n_time, 1 / result.time_step, opt.phase ? " x 3 layers" : ""
    );
    // the cone of influence covers everything, if it is wider than half the input
    const double lowest_valid = 4 * opt.sigma * rate_in / n;
    if (result.freqs.back() < lowest_valid) {
      std::fprintf(
        stderr, "fcwtr: warning: the input is too short for frequencies below %.3g Hz, "
        "these bands contain no values\n", lowest_valid
      );
    }
  }

  result.data.resize(result.n_time * params.fn * result.layers.size());

  const bool show_progress = !opt.quiet && plan.n_batches > 1 && isatty(fileno(stderr));
  scalogram_batch(
    [&](size_t begin, size_t count, float *buffer) {
      std::copy_n(audio.samples.data() + begin, count, buffer);
    },
    n, params, plan, result.data.data(),
    [&](size_t done) {
      if (show_progress) std::fprintf(stderr, "\r%3.0f%%%s", 100.0 * done / n, done == n ? "\n" : "");
    }
  );

  write_result(opt, result);

  if (!opt.quiet) {
    if (opt.format == "raw") {
      // everything that is needed to interpret the file
      std::fprintf(
        stderr,
        "raw data: 32-bit little-endian floats\n"
        "  dimensions: %zu layer(s) x %d frequencies x %zu time steps (time varies fastest)\n",
        result.layers.size(), params.fn, result.n_time
      );
      const std::string begin = format_number(opt.freq_begin), end = format_number(opt.freq_end);
      if (params.fn == 1) {
        std::fprintf(stderr, "  frequency:  %s Hz\n", end.c_str());
      } else {
        std::fprintf(
          stderr,
          opt.linear ? "  frequency:  %s + (%s - %s) * j / %d Hz, j = 0 ... %d\n"
                     : "  frequency:  %s * (%s / %s)^(j / %d) Hz, j = 0 ... %d\n",
          end.c_str(), begin.c_str(), end.c_str(), params.fn - 1, params.fn - 1
        );
      }
      std::fprintf(stderr, "  time:       i * %d / %s s, i = 0 ... %zu\n",
                   params.window_size, format_number(rate_in).c_str(), result.n_time - 1);
    }
    if (opt.output != "-") std::fprintf(stderr, "written to %s\n", opt.output.c_str());
  }
}

} // namespace

int main(int argc, char **argv) {
  #if defined(__AVX__) && defined(__GNUC__)
    if (!__builtin_cpu_supports("avx")) {
      std::fputs("fcwtr: this program was built for processors with AVX support, "
                 "please compile it from source\n", stderr);
      return 1;
    }
  #endif

  try {
    Options opt;
    if (parse_options(argc, argv, opt)) run(opt);
    return 0;
  } catch (const UsageError &e) {
    if (*e.what()) std::fprintf(stderr, "fcwtr: %s\n", e.what());
    std::fputs("Try 'fcwtr --help' for more information.\n", stderr);
    return 2;
  } catch (const std::bad_alloc &) {
    std::fputs("fcwtr: not enough memory, reduce --rate, --width, --bands, or --batch-size\n", stderr);
  } catch (const std::exception &e) {
    std::fprintf(stderr, "fcwtr: %s\n", e.what());
  }
  return 1;
}
