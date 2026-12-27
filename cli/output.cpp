#include "output.h"

#include <cerrno>
#include <cstdint>
#include <cstring>
#include <limits>
#include <stdexcept>

namespace {

void write_bytes(FILE *file, const void *data, size_t size) {
  if (size > 0 && std::fwrite(data, 1, size, file) != size) {
    throw std::runtime_error(std::string("write error: ") + std::strerror(errno));
  }
}

template <typename Uint>
void append(std::string &out, Uint bits, bool big_endian) {
  const int size = sizeof(Uint);
  for (int i = 0; i < size; i++) {
    out.push_back((char)((bits >> (8 * (big_endian ? size - 1 - i : i))) & 0xFF));
  }
}

void append_float(std::string &out, float value, bool big_endian) {
  uint32_t bits;
  std::memcpy(&bits, &value, sizeof bits);
  append(out, bits, big_endian);
}

void append_double(std::string &out, double value, bool big_endian) {
  uint64_t bits;
  std::memcpy(&bits, &value, sizeof bits);
  append(out, bits, big_endian);
}

void write_floats(FILE *file, const float *data, size_t n, bool big_endian) {
  const size_t block = 1 << 14;
  std::string buffer;
  for (size_t begin = 0; begin < n; begin += block) {
    buffer.clear();
    for (size_t i = begin; i < n && i < begin + block; i++) {
      append_float(buffer, data[i], big_endian);
    }
    write_bytes(file, buffer.data(), buffer.size());
  }
}

// --- NetCDF ---------------------------------------------------------------
// See https://docs.unidata.ucar.edu/netcdf-c/current/file_format_specifications.html

enum { NC_CHAR = 2, NC_FLOAT = 5, NC_DOUBLE = 6 };
enum { TAG_DIMENSION = 0x0A, TAG_VARIABLE = 0x0B, TAG_ATTRIBUTE = 0x0C };

void nc_int(std::string &out, uint32_t value) { append(out, value, true); }

// (names and text are padded to a multiple of 4 bytes)
void nc_text(std::string &out, const std::string &text) {
  nc_int(out, (uint32_t)text.size());
  out += text;
  while (out.size() % 4 != 0) out.push_back('\0');
}

class Attributes {
public:
  Attributes &text(const std::string &name, const std::string &value) {
    header(name, NC_CHAR);
    nc_text(bytes, value);
    return *this;
  }
  Attributes &number(const std::string &name, double value) {
    header(name, NC_DOUBLE);
    nc_int(bytes, 1);
    append_double(bytes, value, true);
    return *this;
  }
  Attributes &number(const std::string &name, float value) {
    header(name, NC_FLOAT);
    nc_int(bytes, 1);
    append_float(bytes, value, true);
    return *this;
  }
  void write(std::string &out) const {
    nc_int(out, TAG_ATTRIBUTE);
    nc_int(out, count);
    out += bytes;
  }

private:
  void header(const std::string &name, uint32_t type) {
    count++;
    nc_text(bytes, name);
    nc_int(bytes, type);
  }
  // (everything is a multiple of 4 bytes, so padding within `bytes` is correct)
  std::string bytes;
  uint32_t count = 0;
};

struct Variable {
  std::string name;
  std::vector<uint32_t> dims;
  Attributes attributes;
  uint32_t type;
  uint64_t size; // bytes (always a multiple of 4)
};

std::string nc_header(const Result &r, const std::vector<Variable> &variables,
                      const Attributes &global, bool large, size_t header_size) {
  std::string out("CDF");
  out.push_back(large ? 2 : 1);
  nc_int(out, 0); // number of records

  nc_int(out, TAG_DIMENSION);
  nc_int(out, 2);
  nc_text(out, "frequency");
  nc_int(out, (uint32_t)r.freqs.size());
  nc_text(out, "time");
  nc_int(out, (uint32_t)r.n_time);

  global.write(out);

  nc_int(out, TAG_VARIABLE);
  nc_int(out, (uint32_t)variables.size());
  uint64_t offset = header_size;
  for (const Variable &v : variables) {
    nc_text(out, v.name);
    nc_int(out, (uint32_t)v.dims.size());
    for (uint32_t d : v.dims) nc_int(out, d);
    v.attributes.write(out);
    nc_int(out, v.type);
    // (sizes that do not fit are marked like this, readers use the dimensions)
    nc_int(out, v.size > 0xFFFFFFFCu ? 0xFFFFFFFFu : (uint32_t)v.size);
    if (large) append(out, offset, true); else nc_int(out, (uint32_t)offset);
    offset += v.size;
  }
  return out;
}

} // namespace

void write_netcdf(FILE *file, const Result &r) {
  const uint64_t layer_values = (uint64_t)r.freqs.size() * r.n_time;
  const uint64_t max_int = std::numeric_limits<int32_t>::max();

  // Limits of the format. (Only the last variable may be larger than 4 GiB.)
  if (r.n_time > max_int || r.freqs.size() > max_int ||
      (r.layers.size() > 1 && layer_values * 4 > 0xFFFFFFFCu)) {
    throw std::runtime_error(
      "the result is too large for the NetCDF format, "
      "reduce --rate or --bands, or use --format raw"
    );
  }

  std::vector<Variable> variables;
  variables.push_back({
    "frequency", {0},
    Attributes().text("units", "Hz").text("long_name", "center frequency of the band"),
    NC_DOUBLE, (uint64_t)r.freqs.size() * 8
  });
  variables.push_back({
    "time", {1},
    Attributes().text("units", "s").text("long_name", "start of the time step"),
    NC_DOUBLE, (uint64_t)r.n_time * 8
  });
  for (const std::string &layer : r.layers) {
    Attributes a;
    if (layer == "modulus") {
      a.text("long_name", "modulus of the wavelet transform (root mean square over the time step)");
    } else if (layer == "inst_freq") {
      a.text("long_name", "instantaneous frequency").text("units", "Hz");
    } else {
      a.text("long_name", "phase coherence").text("units", "1");
    }
    a.number("_FillValue", std::numeric_limits<float>::quiet_NaN());
    variables.push_back({layer, {0, 1}, a, NC_FLOAT, layer_values * 4});
  }

  Attributes global;
  global
    .text("title", "Continuous wavelet transform (Morlet wavelet)")
    .text("source", "fcwtr " + r.version)
    .number("sigma", r.sigma)
    .number("input_sample_rate", r.input_sample_rate)
    .number("output_sample_rate", 1 / r.time_step)
    .text("frequency_scale", r.linear ? "linear" : "log");

  uint64_t data_size = 0;
  for (const Variable &v : variables) data_size += v.size;

  // The "classic" format is understood by all readers, but offsets are limited
  // to 2 GiB. (The size of the header does not depend on the offsets in it.)
  const bool large = data_size > max_int - (1 << 20);
  const size_t header_size = nc_header(r, variables, global, large, 0).size();
  const std::string header = nc_header(r, variables, global, large, header_size);
  write_bytes(file, header.data(), header.size());

  std::string axis;
  for (double f : r.freqs) append_double(axis, f, true);
  for (size_t i = 0; i < r.n_time; i++) append_double(axis, i * r.time_step, true);
  write_bytes(file, axis.data(), axis.size());

  write_floats(file, r.data.data(), r.data.size(), true);
}

void write_raw(FILE *file, const Result &r) {
  write_floats(file, r.data.data(), r.data.size(), false);
}
