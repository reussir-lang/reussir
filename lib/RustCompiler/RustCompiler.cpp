//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
///
/// \file
/// This file implements helpers for locating and invoking the Rust compiler.
///
//===----------------------------------------------------------------------===//

#include "Reussir/RustCompiler.h"
#include "reussir_polyffi_cache.h"
#include <array>
#include <cstdint>
#include <cstdlib>
#include <llvm/ADT/STLExtras.h>
#include <llvm/ADT/SmallString.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/ADT/StringExtras.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/Bitcode/BitcodeReader.h>
#include <llvm/IR/Module.h>
#include <llvm/Support/BLAKE3.h>
#include <llvm/Support/Error.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/FileUtilities.h>
#include <llvm/Support/MemoryBuffer.h>
#include <llvm/Support/Path.h>
#include <llvm/Support/Program.h>
#include <memory>
#include <optional>
#include <system_error>

#ifdef _WIN32
#define EXEC_SUFFIX ".exe"
#else
#define EXEC_SUFFIX ""
#endif

#ifdef _WIN32
#define LIB_NAME "reussir_rt.dll"
#elif defined(__APPLE__)
#define LIB_NAME "libreussir_rt.dylib"
#else
#define LIB_NAME "libreussir_rt.so"
#endif

namespace reussir {
namespace {
constexpr std::array<llvm::StringRef, 9> RUSTC_HINTS = {
    "rustc" EXEC_SUFFIX,
    "build/bin/rustc" EXEC_SUFFIX,
    "bin/rustc" EXEC_SUFFIX,
    "../bin/rustc" EXEC_SUFFIX,
    "../../bin/rustc" EXEC_SUFFIX,
    "../../../bin/rustc" EXEC_SUFFIX,
    "/usr/bin/rustc" EXEC_SUFFIX,
    "/usr/local/bin/rustc" EXEC_SUFFIX,
    "/opt/reussir/bin/rustc" EXEC_SUFFIX,
};
constexpr std::array<llvm::StringRef, 14> RUSTC_DEPS_HINTS = {
    "lib/" LIB_NAME,
    "../lib/" LIB_NAME,
    "../../lib/" LIB_NAME,
    "../../../lib/" LIB_NAME,
    "bin/" LIB_NAME,
    "../bin/" LIB_NAME,
    "../../bin/" LIB_NAME,
    "../../../bin/" LIB_NAME,
    "/usr/lib/" LIB_NAME,
    "/usr/local/lib/" LIB_NAME,
    "/opt/reussir/lib/" LIB_NAME,
};

} // namespace

llvm::StringRef findRustCompiler(llvm::StringRef preferred) {
  // an explicit path from the driver wins over the environment and the probe
  if (!preferred.empty())
    return preferred;
  // first check if REUSSIR_RUSTC is set
  if (const char *env_p = std::getenv("REUSSIR_RUSTC"))
    return env_p;
  // A bare `rustc` is the normal installation shape. ExecuteAndWait requires
  // a resolved program path, so recognize PATH here before trying the
  // project-relative fallback locations below.
  if (llvm::sys::findProgramByName(RUSTC_HINTS.front()))
    return RUSTC_HINTS.front();
  // locate rustc in known paths
  for (const auto &path : llvm::drop_begin(RUSTC_HINTS)) {
    if (llvm::sys::fs::exists(path))
      return path;
  }

  return "";
}

llvm::SmallVector<std::string>
findRustCompilerDeps(llvm::ArrayRef<llvm::StringRef> preferred) {
  // explicit directories from the driver win over the environment and the
  // probe
  if (!preferred.empty()) {
    llvm::SmallVector<std::string> dirs;
    for (llvm::StringRef dir : preferred)
      if (!dir.empty())
        dirs.push_back(dir.str());
    if (!dirs.empty())
      return dirs;
  }
  // first check if REUSSIR_RUSTC_DEPS is set; it may list several directories
  // separated by the platform's environment path separator
  if (const char *env_p = std::getenv("REUSSIR_RUSTC_DEPS")) {
    llvm::SmallVector<std::string> dirs;
    llvm::SmallVector<llvm::StringRef> parts;
    llvm::StringRef(env_p).split(parts, llvm::sys::EnvPathSeparator,
                                 /*MaxSplit=*/-1, /*KeepEmpty=*/false);
    for (llvm::StringRef dir : parts)
      dirs.push_back(dir.str());
    if (!dirs.empty())
      return dirs;
  }
  for (const auto &path : RUSTC_DEPS_HINTS) {
    if (llvm::sys::fs::exists(path))
      return {llvm::sys::path::parent_path(path).str()};
  }
  return {};
}

namespace {
std::unique_ptr<llvm::MemoryBuffer>
invokeRustc(llvm::StringRef sourceCode, llvm::StringRef rustcPath,
            llvm::ArrayRef<llvm::StringRef> options,
            llvm::raw_ostream &diagnostics) {
  // Create a temporary file for the source code
  llvm::SmallString<32> srcFilePath;
  llvm::SmallString<32> resultBitcodeFilePath;
  std::error_code srcFileCode = llvm::sys::fs::createUniqueFile(
      "reussir_rust_module_%%%%%%.rs", srcFilePath);
  if (srcFileCode) {
    diagnostics << "Could not create temporary Rust source file\n";
    return nullptr;
  }
  llvm::FileRemover srcFileRemover(srcFilePath);
  std::error_code resultBitcodeFileCode = llvm::sys::fs::createUniqueFile(
      "reussir_rust_module_%%%%%%.bc", resultBitcodeFilePath);
  if (resultBitcodeFileCode) {
    diagnostics << "Could not create temporary Rust bitcode file\n";
    return nullptr;
  }
  llvm::FileRemover resultBitcodeFileRemover(resultBitcodeFilePath);
  {
    int fd = -1;
    std::error_code code = llvm::sys::fs::openFileForWrite(srcFilePath, fd);
    if (code) {
      diagnostics << "Could not open temporary file for writing: "
                  << code.message() << "\n";
      return nullptr;
    }
    llvm::raw_fd_ostream srcStream(fd, /*shouldClose=*/true);
    srcStream << sourceCode;
    srcStream.flush();
  }
  // Prepare rustc command
  llvm::SmallVector<llvm::StringRef, 24> args = {"rustc", srcFilePath, "-o",
                                                 resultBitcodeFilePath};
  llvm::append_range(args, options);
  // Capture both streams. A rustc wrapper can write to either one.
  std::array<llvm::SmallString<128>, 2> paths;
  std::array<llvm::FileRemover, 2> removers;
  for (auto [path, remover] : llvm::zip_equal(paths, removers)) {
    if (auto error =
            llvm::sys::fs::createTemporaryFile("reussir-rust", "log", path)) {
      diagnostics << "Could not create the Rust diagnostic file: "
                  << error.message() << "\n";
      return nullptr;
    }
    remover.setFile(path);
  }
  const std::optional<llvm::StringRef> redirects[] = {
      std::nullopt, paths[0].str(), paths[1].str()};
  std::string executionError;
  int code = llvm::sys::ExecuteAndWait(rustcPath, args, std::nullopt, redirects,
                                       /*SecondsToWait=*/0, /*MemoryLimit=*/0,
                                       &executionError);
  for (const auto &path : paths) {
    if (auto buffer = llvm::MemoryBuffer::getFile(path))
      diagnostics << (*buffer)->getBuffer();
    else
      diagnostics << "Could not read the Rust diagnostic file: "
                  << buffer.getError().message() << "\n";
  }
  if (code != 0) {
    diagnostics << "Rust compilation failed with exit code " << code << "\n";
    if (!executionError.empty())
      diagnostics << "Failed to execute rustc: " << executionError << "\n";
    diagnostics << "Full command: " << rustcPath << " ";
    // args[0] is argv[0], not a second command-line argument.
    llvm::interleave(llvm::drop_begin(args), diagnostics, " ");
    diagnostics << "\n";
    return nullptr;
  }
  // Load the bitcode file into a buffer
  std::unique_ptr<llvm::MemoryBuffer> buffer;
  {
    auto bufferOrErr = llvm::MemoryBuffer::getFile(resultBitcodeFilePath);
    if (!bufferOrErr) {
      diagnostics << "Failed to read bitcode file: "
                  << bufferOrErr.getError().message() << "\n";
      return {};
    }
#ifdef _WIN32
    buffer = llvm::MemoryBuffer::getMemBufferCopy((*bufferOrErr)->getBuffer());
#else
    buffer = std::move(*bufferOrErr);
#endif
  }
  return buffer;
}

void cacheDiagnostic(const uint8_t *data, size_t size, void *context) {
  *static_cast<llvm::raw_ostream *>(context)
      << "Polyffi cache: "
      << llvm::StringRef(reinterpret_cast<const char *>(data), size) << "\n";
}

// Dependencies are baked by rene and fixed at the call boundary. Identify the
// compilation request, without reading or watching the contents of libraries.
void hashField(llvm::BLAKE3 &hasher, llvm::StringRef field) {
  uint64_t size = field.size();
  uint8_t length[8];
  for (unsigned i = 0; i != 8; ++i)
    length[i] = static_cast<uint8_t>(size >> (i * 8));
  hasher.update(length);
  hasher.update(field);
}

struct Compilation {
  llvm::StringRef source;
  llvm::StringRef rustc;
  llvm::ArrayRef<llvm::StringRef> options;
  llvm::raw_ostream &diagnostics;
  std::unique_ptr<llvm::MemoryBuffer> bitcode;

  static bool produce(void *context, ReussirPolyffiCacheProduced *result) {
    auto &request = *static_cast<Compilation *>(context);
    request.bitcode = invokeRustc(request.source, request.rustc,
                                  request.options, request.diagnostics);
    if (!request.bitcode)
      return false;
    result->data =
        reinterpret_cast<const uint8_t *>(request.bitcode->getBufferStart());
    result->size = request.bitcode->getBufferSize();
    return true;
  }

  static void receive(const uint8_t *data, size_t size, void *context) {
    auto &request = *static_cast<Compilation *>(context);
    if (!request.bitcode)
      request.bitcode = llvm::MemoryBuffer::getMemBufferCopy(
          llvm::StringRef(reinterpret_cast<const char *>(data), size),
          "polyffi-cache");
  }
};
} // namespace

void PolyffiCacheCloser::operator()(ReussirPolyffiCache *cache) const {
  reussir_polyffi_cache_close(cache);
}

PolyffiCache openPolyffiCache(llvm::raw_ostream &diagnostics) {
  return PolyffiCache(
      reussir_polyffi_cache_open(cacheDiagnostic, &diagnostics));
}

const PolyffiCache &SharedPolyffiCache::get(llvm::raw_ostream &diagnostics) {
  std::call_once(opened, [this] {
    llvm::raw_string_ostream os(failure);
    cache = openPolyffiCache(os);
  });
  diagnostics << failure;
  return cache;
}

std::unique_ptr<llvm::MemoryBuffer> compileRustSourceToBitcode(
    llvm::LLVMContext &context, llvm::StringRef sourceCode,
    llvm::ArrayRef<llvm::StringRef> additionalArgs, llvm::StringRef rustcPath,
    llvm::ArrayRef<llvm::StringRef> rustcDepsDirs, const PolyffiCache *cache,
    llvm::raw_ostream &diagnostics) {
  rustcPath = findRustCompiler(rustcPath);
  // ExecuteAndWait does not search PATH: its Program parameter is expected to
  // have come from findProgramByName. Resolve explicit/env bare names as well
  // as the default discovery result before spawning.
  auto resolvedRustc = llvm::sys::findProgramByName(rustcPath);
  if (!resolvedRustc) {
    diagnostics << "Could not find rustc executable `" << rustcPath << "`\n";
    return nullptr;
  }
  llvm::SmallString<128> rustcExecutable(*resolvedRustc);
  if (auto error = llvm::sys::fs::make_absolute(rustcExecutable)) {
    diagnostics << "Could not resolve rustc executable: " << error.message()
                << "\n";
    return nullptr;
  }
  rustcPath = rustcExecutable;
  llvm::SmallVector<std::string> rustcDepsPaths =
      findRustCompilerDeps(rustcDepsDirs);
  if (rustcPath.empty() || rustcDepsPaths.empty()) {
    llvm::SmallString<16> cwd;
    auto code = llvm::sys::fs::current_path(cwd);
    if (code) {
      cwd = "<unknown>";
    }
    diagnostics << "Could not find rustc or its dependencies, current "
                   "working directory: "
                << cwd << "\n";
    return nullptr;
  }
  for (std::string &depsPath : rustcDepsPaths) {
    llvm::StringRef path = depsPath;
    llvm::StringRef kind;
    for (llvm::StringRef prefix :
         {"dependency=", "crate=", "native=", "framework=", "all="}) {
      if (path.consume_front(prefix)) {
        kind = prefix;
        break;
      }
    }
    llvm::SmallString<128> absolute(path);
    if (auto error = llvm::sys::fs::make_absolute(absolute)) {
      diagnostics << "Could not resolve Rust library directory: "
                  << error.message() << "\n";
      return nullptr;
    }
    depsPath = (kind + absolute).str();
  }
  // rustc's options, without the source and output files: the cache key
  // leaves out these temporary files, whose random names reach the output
  // only as the crate's name, the module's source file name and the file
  // names of panic locations, random anyway.
  llvm::SmallVector<llvm::StringRef, 24> options = {
      "-A", "warnings", "--crate-type", "cdylib", "--emit=llvm-bc"};
  for (const std::string &depsPath : rustcDepsPaths) {
    options.push_back("-L");
    options.push_back(depsPath);
  }
  for (auto arg : additionalArgs)
    options.push_back(arg);
  llvm::BLAKE3 hasher;
  hashField(hasher, "reussir-polyffi-bitcode-v2");
  hashField(hasher, rustcPath);
  hashField(hasher, sourceCode);
  for (llvm::StringRef option : options)
    hashField(hasher, option);
  auto key = hasher.final();

  PolyffiCache opened;
  if (!cache) {
    opened = openPolyffiCache(diagnostics);
    cache = &opened;
  }
  if (!*cache)
    return invokeRustc(sourceCode, rustcPath, options, diagnostics);

  Compilation request{sourceCode, rustcPath, options, diagnostics, nullptr};
  uint32_t status = reussir_polyffi_cache_get_or_produce(
      cache->get(), key.data(), Compilation::produce, Compilation::receive,
      [](const uint8_t *data, size_t size, void *context) {
        cacheDiagnostic(data, size,
                        &static_cast<Compilation *>(context)->diagnostics);
      },
      &request);
  if (status == 1)
    return invokeRustc(sourceCode, rustcPath, options, diagnostics);
  return std::move(request.bitcode);
}

std::unique_ptr<llvm::Module>
compileRustSource(llvm::LLVMContext &context, llvm::StringRef sourceCode,
                  llvm::ArrayRef<llvm::StringRef> additionalArgs,
                  llvm::StringRef rustcPath,
                  llvm::ArrayRef<llvm::StringRef> rustcDepsDirs) {
  std::unique_ptr<llvm::MemoryBuffer> bitcode = compileRustSourceToBitcode(
      context, sourceCode, additionalArgs, rustcPath, rustcDepsDirs);
  if (!bitcode)
    return nullptr;
  auto moduleOrErr =
      llvm::parseBitcodeFile(bitcode->getMemBufferRef(), context);
  if (!moduleOrErr) {
    llvm::errs() << "Failed to parse bitcode file: "
                 << llvm::toString(moduleOrErr.takeError()) << "\n";
    return nullptr;
  }
  return std::move(*moduleOrErr);
}
} // namespace reussir
