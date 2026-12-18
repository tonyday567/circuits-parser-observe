// simdjson-micro: full DOM parse + minify for each JSONL line.
//
// Build:
//   c++ -O3 -std=c++17 bench/Simdjson.cpp -o dist-newstyle/simdjson-micro \
//     $(pkg-config --cflags --libs simdjson)
// Run:
//   dist-newstyle/simdjson-micro dom|minify FILE > /dev/null
//
// The dom arm fully parses each document. The minify arm is a native
// structural/UTF-8 scanner without DOM construction; it is not full JSON
// validation (for example, it accepts a trailing comma). Both deliberately
// process each line separately, avoiding document_stream's lookahead thread.
#include <simdjson.h>

#include <cstddef>
#include <iostream>
#include <string>
#include <string_view>

int main(int argc, char **argv) {
  if (argc != 3 || (std::string_view(argv[1]) != "dom" && std::string_view(argv[1]) != "minify")) {
    std::cerr << "usage: simdjson-micro dom|minify FILE\n";
    return 2;
  }
  const std::string_view mode = argv[1];
  try {
    const simdjson::padded_string input = simdjson::padded_string::load(argv[2]);
    simdjson::dom::parser parser;
    std::size_t documents = 0;
    std::size_t output_bytes = 0;
    std::size_t start = 0;
    while (start < input.size()) {
      std::size_t end = start;
      while (end < input.size() && input.data()[end] != '\n') {
        ++end;
      }
      const std::size_t length = end - start;
      if (length != 0) {
        std::string output;
        if (mode == "dom") {
          simdjson::dom::element doc = parser.parse(input.data() + start, length);
          output = simdjson::minify(doc);
        } else {
          output.resize(length);
          std::size_t output_length = length;
          const auto error = simdjson::minify(input.data() + start, length, output.data(), output_length);
          if (error) {
            throw simdjson::simdjson_error(error);
          }
          output.resize(output_length);
        }
        std::cout.write(output.data(), static_cast<std::streamsize>(output.size()));
        std::cout.put('\n');
        ++documents;
        output_bytes += output.size();
      }
      start = end + 1;
    }
    std::cerr << "documents=" << documents << " output-bytes=" << output_bytes << "\n";
    return 0;
  } catch (const simdjson::simdjson_error &error) {
    std::cerr << "simdjson: " << error.what() << "\n";
    return 1;
  }
}
