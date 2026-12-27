// Tests of the command line tool.
// Usage: test_fcwtr PROGRAM MANPAGE

#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <iterator>
#include <string>
#include <vector>

#ifndef _WIN32
  #include <sys/wait.h>
#endif

namespace fs = std::filesystem;

static int n_failed = 0, n_checks = 0;
#define CHECK(cond) do { \
    n_checks++; \
    if (!(cond)) { n_failed++; std::printf("FAILED line %d: %s\n", __LINE__, #cond); } \
  } while (0)

static std::string program;
static fs::path dir;

static std::string path(const std::string &name) { return (dir / name).string(); }

static std::string read_file(const std::string &name) {
  std::ifstream f(path(name), std::ios::binary);
  return std::string(std::istreambuf_iterator<char>(f), {});
}

// runs the program within the test directory, returns the exit status
static int run(const std::string &args) {
  #ifdef _WIN32
    const std::string cd = "cd /d \"";
  #else
    const std::string cd = "cd \"";
  #endif
  const std::string cmd =
    cd + dir.string() + "\" && \"" + program + "\" " + args + " 2> stderr.txt";
  const int status = std::system(cmd.c_str());
  #ifdef _WIN32
    return status;
  #else
    return WIFEXITED(status) ? WEXITSTATUS(status) : -1;
  #endif
}

static void put(std::string &s, uint32_t v, int bytes) {
  for (int i = 0; i < bytes; i++) s.push_back((char)((v >> (8 * i)) & 0xFF));
}

// 16 bit WAV file with one sine wave per channel
static void write_wav(const std::string &name, int rate, int n, std::vector<double> freqs) {
  const int ch = (int)freqs.size();
  std::string s = "RIFF";
  put(s, 36 + n * ch * 2, 4); s += "WAVEfmt ";
  put(s, 16, 4); put(s, 1, 2); put(s, ch, 2); put(s, rate, 4);
  put(s, rate * ch * 2, 4); put(s, ch * 2, 2); put(s, 16, 2);
  s += "data"; put(s, n * ch * 2, 4);
  for (int i = 0; i < n; i++) {
    for (double f : freqs) {
      put(s, (uint16_t)(int16_t)std::lround(16384 * std::sin(2 * M_PI * f * i / rate)), 2);
    }
  }
  std::ofstream(path(name), std::ios::binary) << s;
}

static uint32_t get_u32(const std::string &s, size_t pos, bool big_endian) {
  uint32_t v = 0;
  for (int i = 0; i < 4; i++) {
    v |= (uint32_t)(unsigned char)s[pos + i] << (8 * (big_endian ? 3 - i : i));
  }
  return v;
}

static std::vector<float> get_floats(const std::string &s, size_t begin, bool big_endian) {
  std::vector<float> x((s.size() - begin) / 4);
  for (size_t i = 0; i < x.size(); i++) {
    const uint32_t v = get_u32(s, begin + 4 * i, big_endian);
    std::memcpy(&x[i], &v, 4);
  }
  return x;
}

static std::vector<float> read_raw(const std::string &name) {
  return get_floats(read_file(name), 0, false);
}

// band with the largest value at time step t
static int peak(const std::vector<float> &x, int bands, int steps, int t) {
  int best = 0;
  for (int f = 1; f < bands; f++) if (x[f * steps + t] > x[best * steps + t]) best = f;
  return best;
}

int main(int argc, char **argv) {
  if (argc != 3) return 2;
  program = fs::absolute(argv[1]).string();
  std::ifstream man_file(argv[2]);
  std::string man(std::istreambuf_iterator<char>(man_file), {});

  dir = fs::temp_directory_path() / ("fcwtr-test-" + std::to_string(std::rand()) + "-" +
                                     std::to_string((unsigned long long)(uintptr_t)&argc));
  fs::create_directory(dir);

  // --- content: linear bands at 1000, 900, ..., 100 Hz; 2 s with 50 steps/s
  write_wav("in.wav", 8000, 16000, {400, 700});
  const std::string opts = " --scale linear --freq-begin 100 --freq-end 1000 --bands 10 --rate 50 ";
  CHECK(run("in.wav -o one.raw --channel 1" + opts) == 0);
  CHECK(run("in.wav -o two.raw --channel 2" + opts) == 0);
  CHECK(run("in.wav -o mix.raw" + opts) == 0);
  const std::string info = read_file("stderr.txt");
  CHECK(info.find("1 layer(s) x 10 frequencies x 100 time steps") != std::string::npos);
  CHECK(info.find("1000 + (100 - 1000) * j / 9 Hz") != std::string::npos);
  CHECK(info.find("i * 160 / 8000 s") != std::string::npos);
  const std::vector<float> one = read_raw("one.raw"), two = read_raw("two.raw"), mix = read_raw("mix.raw");
  CHECK(one.size() == 10 * 100 && two.size() == one.size() && mix.size() == one.size());
  if (one.size() == 1000 && two.size() == 1000 && mix.size() == 1000) {
    CHECK(peak(one, 10, 100, 50) == 6);
    CHECK(peak(two, 10, 100, 50) == 3);
    CHECK(std::fabs(mix[6 * 100 + 50] / one[6 * 100 + 50] - 0.5) < 0.01);
    CHECK(std::fabs(mix[3 * 100 + 50] / two[3 * 100 + 50] - 0.5) < 0.01);
    // boundaries: 2 * 8 / 100 Hz = 0.16 s = 8 steps at the lowest frequency
    CHECK(std::isnan(one[9 * 100 + 6]) && !std::isnan(one[9 * 100 + 8]));
    CHECK(std::isnan(one[9 * 100 + 93]) && !std::isnan(one[9 * 100 + 91]));
    CHECK(!std::isnan(one[0 * 100 + 1]));
  }

  // --- phase, and NetCDF contains the same values at its end
  CHECK(run("in.wav -o p.raw --phase --channel 1" + opts) == 0);
  CHECK(run("in.wav -o p.nc --phase --channel 1" + opts) == 0);
  const std::vector<float> p = read_raw("p.raw");
  const std::string nc = read_file("p.nc");
  CHECK(p.size() == 3000 && nc.size() > 12000);
  if (p.size() == 3000 && nc.size() > 12000) {
    CHECK(std::fabs(p[1000 + 6 * 100 + 50] - 400) < 0.1); // instantaneous frequency
    CHECK(p[2000 + 6 * 100 + 50] > 0.99);                 // coherence
    CHECK(nc.compare(0, 4, std::string("CDF\1", 4)) == 0);
    const std::vector<float> values = get_floats(nc, nc.size() - 12000, true);
    CHECK(std::memcmp(values.data(), p.data(), 12000) == 0);
  }

  // --- batches: same result
  CHECK(run("in.wav -o b.raw --channel 1 --batch-size 8192" + opts) == 0);
  const std::vector<float> b = read_raw("b.raw");
  CHECK(b.size() == one.size());
  for (size_t i = 0; i < b.size() && i < one.size(); i++) {
    if (std::isnan(b[i]) != std::isnan(one[i]) || std::fabs(b[i] - one[i]) > 1e-3) {
      CHECK(!"batched result differs");
      break;
    }
  }
  CHECK(run("in.wav -o b2.raw --batch-size 100" + opts) == 1);
  CHECK(!fs::exists(path("b2.raw")));

  // --- pictures: size of the image is at bytes 16 to 23
  const std::string png_magic("\x89PNG\r\n\x1a\n", 8);
  CHECK(run("in.wav -o plain.png --no-axes --width 300 --height 120") == 0);
  const std::string plain = read_file("plain.png");
  CHECK(plain.size() > 24 && plain.compare(0, 8, png_magic) == 0);
  CHECK(plain.size() > 24 && get_u32(plain, 16, true) == 300 && get_u32(plain, 20, true) == 120);
  for (const char *layer : {"modulus", "inst_freq", "coherence"}) {
    CHECK(run(std::string("in.wav -o axes.png --width 300 --height 120 --layer ") + layer) == 0);
    const std::string axes = read_file("axes.png");
    CHECK(axes.size() > 24 && axes.compare(0, 8, png_magic) == 0);
    CHECK(axes.size() > 24 && get_u32(axes, 16, true) > 300 && get_u32(axes, 20, true) > 120);
  }
  CHECK(run("in.wav -o x.png --rate 10") == 2);
  CHECK(run("in.wav -o x.png --layer phase") == 2);
  CHECK(run("in.wav -o x.nc --width 10") == 2);
  CHECK(run("in.wav -o x.nc --db-range 60") == 2);
  CHECK(run("in.wav -o x.raw --db-range 60") == 2);
  CHECK(run("in.wav -o x.png --db-range 60 --layer coherence") == 2);
  CHECK(run("in.wav -o range.png --no-axes --width 300 --height 120 --db-range 80") == 0);
  CHECK(read_file("range.png") != plain);
  CHECK(!fs::exists(path("x.png")));

  // --- standard input and output
  CHECK(run("- -o - -f nc --phase --channel 1" + opts + "< in.wav > pipe.nc") == 0);
  CHECK(read_file("pipe.nc") == nc);
  CHECK(run("- < in.wav") == 2);

  // --- name of the output; existing files are only overwritten with -o
  CHECK(run("in.wav -q" + opts) == 0);
  CHECK(read_file("stderr.txt").empty());
  CHECK(fs::exists(path("in.nc")) && !fs::exists(path("in.nc.part")));
  CHECK(run("in.wav" + opts) == 1);
  CHECK(run("in.wav -o in.nc" + opts) == 0);

  // --- the input must never be overwritten
  const std::string wav = read_file("in.wav");
  CHECK(run("in.wav -f nc -o in.wav" + opts) == 1);
  CHECK(read_file("in.wav") == wav);

  // --- errors
  CHECK(run("") == 2);
  CHECK(run("in.wav in.wav -o x.nc") == 2);
  CHECK(run("--unknown in.wav") == 2);
  CHECK(run("in.wav -o x.xyz") == 2);
  for (const char *bad : {"--sigma 0", "--sigma x", "--rate -1", "--bands 1.5", "--bands 0",
                          "--freq-end 1kk", "--freq-begin nan", "--threads 0", "--scale mel"}) {
    CHECK(run(std::string("in.wav -o x.nc ") + bad) == 2);
  }
  CHECK(run("in.wav -o x.nc --freq-end 4.1k") == 1);
  CHECK(run("in.wav -o x.nc --freq-begin 500 --freq-end 400") == 1);
  CHECK(run("in.wav -o x.nc --rate 9k") == 1);
  CHECK(run("in.wav -o x.nc --channel 3") == 1);
  CHECK(run("missing.wav -o x.nc") == 1);
  CHECK(run("in.wav -o missing/x.nc") == 1);
  std::ofstream(path("text.wav")) << "this is not an audio file";
  CHECK(run("text.wav -o x.nc") == 1);
  std::ofstream(path("empty.wav")).flush();
  CHECK(run("empty.wav -o x.nc") == 1);
  CHECK(!fs::exists(path("x.nc")));

  // --- very short input
  write_wav("short.wav", 8000, 1, {400});
  CHECK(run("short.wav -o short.raw") == 0);

  // --- help, version, and man page agree
  CHECK(run("--version > version.txt") == 0);
  CHECK(run("--help > help.txt") == 0);
  const std::string help = read_file("help.txt");
  int n_options = 0;
  for (size_t pos = 0; (pos = help.find("--", pos)) != std::string::npos; ) {
    size_t end = pos + 2;
    while (end < help.size() && (std::isalpha((unsigned char)help[end]) || help[end] == '-')) end++;
    std::string roff;
    for (char c : help.substr(pos, end - pos)) roff += (c == '-') ? "\\-" : std::string(1, c);
    if (man.find(roff) == std::string::npos) {
      std::printf("not in the man page: %s\n", roff.c_str());
      CHECK(!"option is missing in the man page");
    }
    n_options++;
    pos = end;
  }
  CHECK(n_options >= 15);

  fs::remove_all(dir);
  std::printf("%d checks, %d failed\n", n_checks, n_failed);
  return n_failed > 0;
}
