/* The data files of the aihc package, in the executable.
 *
 * #embed reads each file while the compiler compiles this file. A path in
 * #embed is relative to this file, as in #include. Thus a build needs no
 * generated file, no installation, and no aihc_datadir variable. The paths
 * in the table are relative to the data directory. Each file in the
 * data-files field of aihc.cabal needs a block in this file. The test
 * test_embeddedDataFiles finds a file that this file lacks.
 */
#include <stdint.h>

static const unsigned char file0[] = {
#embed "../compiler/native/runtime/Guest.hs"
};

static const unsigned char file1[] = {
#embed "../compiler/native/runtime/aihc_repl_engine.c"
};

static const unsigned char file2[] = {
#embed "../compiler/wasm/runtime/Guest.hs"
};

static const unsigned char file3[] = {
#embed "../compiler/wasm/runtime/driver.mjs"
};

static const unsigned char file4[] = {
#embed "../compiler/wasm/runtime/engine-core.mjs"
};

static const unsigned char file5[] = {
#embed "../compiler/wasm/runtime/wit/command.wit"
};

static const unsigned char file6[] = {
#embed "../compiler/wasm/runtime/wit/deps/cli.wit"
};

static const unsigned char file7[] = {
#embed "../compiler/wasm/runtime/wit/deps/clocks.wit"
};

static const unsigned char file8[] = {
#embed "../compiler/wasm/runtime/wit/deps/filesystem.wit"
};

static const unsigned char file9[] = {
#embed "../compiler/wasm/runtime/wit/deps/http.wit"
};

struct aihc_data_file {
  const char *path;
  const unsigned char *contents;
  uint64_t size;
};

static const struct aihc_data_file files[] = {
    {"compiler/native/runtime/Guest.hs", file0, sizeof file0},
    {"compiler/native/runtime/aihc_repl_engine.c", file1, sizeof file1},
    {"compiler/wasm/runtime/Guest.hs", file2, sizeof file2},
    {"compiler/wasm/runtime/driver.mjs", file3, sizeof file3},
    {"compiler/wasm/runtime/engine-core.mjs", file4, sizeof file4},
    {"compiler/wasm/runtime/wit/command.wit", file5, sizeof file5},
    {"compiler/wasm/runtime/wit/deps/cli.wit", file6, sizeof file6},
    {"compiler/wasm/runtime/wit/deps/clocks.wit", file7, sizeof file7},
    {"compiler/wasm/runtime/wit/deps/filesystem.wit", file8, sizeof file8},
    {"compiler/wasm/runtime/wit/deps/http.wit", file9, sizeof file9},
};

uint64_t aihc_data_file_count(void) { return sizeof files / sizeof files[0]; }

const char *aihc_data_file_path(uint64_t index) { return files[index].path; }

const unsigned char *aihc_data_file_contents(uint64_t index) {
  return files[index].contents;
}

uint64_t aihc_data_file_size(uint64_t index) { return files[index].size; }
