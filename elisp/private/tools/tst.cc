// Copyright 2020-2026 Google LLC
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
//     https://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

#include "elisp/private/tools/tst.h"

#include <cstdint>
#include <fstream>
#include <ios>
#include <locale>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include "absl/log/log.h"
#include "absl/status/status.h"
#include "absl/status/status_macros.h"
#include "absl/status/statusor.h"
#include "absl/strings/escaping.h"
#include "absl/strings/numbers.h"
#include "absl/strings/str_format.h"
#include "absl/time/clock.h"
#include "absl/time/time.h"
#include "absl/types/span.h"

#include "elisp/private/tools/load.h"
#include "elisp/private/tools/manifest.h"
#include "elisp/private/tools/numeric.h"
#include "elisp/private/tools/platform.h"
#include "elisp/private/tools/runfiles.h"
#include "elisp/private/tools/system.h"

namespace rules_elisp {

static absl::StatusOr<NativeString> QuoteArg(const NativeStringView arg) {
  if constexpr (!kWindows) return NativeString(arg);
  ABSL_ASSIGN_OR_RETURN(const std::string utf8, ToNarrow(arg, Encoding::kUtf8));
  return ToNative(absl::UrlEscape(utf8), Encoding::kAscii);
}

// Try to look up inaccessible files in the coverage manifest as runfiles.
//
// We do this here so that the Emacs Lisp code doesn’t have to depend on the
// runfiles library.
static absl::Status FixCoverageManifest(const FileName& manifest_file,
                                        const Runfiles& runfiles) {
  std::vector<std::string> files;
  {
    std::ifstream stream(manifest_file.string(),
                         std::ios::in | std::ios::binary);
    stream.imbue(std::locale::classic());
    if (!stream.is_open() || !stream.good()) {
      return absl::FailedPreconditionError(absl::StrFormat(
          "Cannot open coverage manifest %s for reading", manifest_file));
    }
    std::string line;
    while (std::getline(stream, line)) files.push_back(std::move(line));
    if (stream.bad()) {
      return absl::FailedPreconditionError(absl::StrFormat(
          "Reading coverage manifest %s failed", manifest_file));
    }
  }
  bool edited = false;
  for (std::string& file : files) {
    const absl::StatusOr<NativeString> native = ToNative(file, Encoding::kUtf8);
    if (!native.ok()) continue;
    const absl::StatusOr<FileName> name = FileName::FromString(*native);
    if (!name.ok() || name->IsAbsolute() || FileExists(*name)) continue;
    const absl::StatusOr<FileName> resolved = runfiles.Resolve(file);
    if (!resolved.ok() || !FileExists(*resolved)) continue;
    const absl::StatusOr<std::string> narrow =
        ToNarrow(resolved->string(), Encoding::kUtf8);
    if (!narrow.ok()) continue;
    file = *std::move(narrow);
    edited = true;
  }
  if (!edited) return absl::OkStatus();

  std::ofstream stream(manifest_file.string(),
                       std::ios::out | std::ios::trunc | std::ios::binary);
  stream.imbue(std::locale::classic());
  if (!stream.is_open() || !stream.good()) {
    return absl::FailedPreconditionError(absl::StrFormat(
        "Cannot open coverage manifest %s for writing", manifest_file));
  }
  for (const std::string& file : files) {
    const std::optional<std::streamsize> length =
        CastNumber<std::streamsize>(file.length());
    if (!length.has_value()) {
      return absl::DataLossError(
          absl::StrFormat("Line too long (%u bytes)", file.length()));
    }
    stream.write(file.data(), *length);
    stream.put('\n');
  }
  stream.flush();
  if (!stream.good()) {
    return absl::DataLossError(
        absl::StrFormat("Writing coverage manifest %s failed", manifest_file));
  }
  return absl::OkStatus();
}

static absl::StatusOr<int> RunTest(
    const Options& opts, absl::Span<const NativeStringView> original_args) {
  ABSL_ASSIGN_OR_RETURN(
      const Runfiles runfiles,
      Runfiles::Create(ExecutableKind::kTest, BAZEL_CURRENT_REPOSITORY,
                       original_args));
  ABSL_ASSIGN_OR_RETURN(const std::string wrapper,
                        ToNarrow(opts.wrapper, Encoding::kAscii));
  ABSL_ASSIGN_OR_RETURN(const FileName emacs, runfiles.Resolve(wrapper));

  ABSL_ASSIGN_OR_RETURN(Environment orig_env, Environment::Current());

  // Before Bazel 9.4, Bazel doesn’t set HOME
  // (cf. https://github.com/bazelbuild/bazel/pull/31438), causing Emacs to use
  // the calling user’s home directory for its ‘user-emacs-directory’, which
  // could cause tests to accidentally write there.  Work around this by passing
  // --init-directory with a temporary directory.
  // TODO: Remove this once we drop support for Bazel 9.4 and below.
  ABSL_ASSIGN_OR_RETURN(const FileName temp_dir,
                        FileName::FromString(orig_env.Get(
                            RULES_ELISP_NATIVE_LITERAL("TEST_TMPDIR"))),
                        _ << "environment variable TEST_TMPDIR unset or empty");
  ABSL_ASSIGN_OR_RETURN(const FileName init_dir,
                        temp_dir.Child(RULES_ELISP_NATIVE_LITERAL("emacs")));

  std::vector<NativeString> emacs_args = {
      RULES_ELISP_NATIVE_LITERAL("--quick"),
      RULES_ELISP_NATIVE_LITERAL("--batch"),
      RULES_ELISP_NATIVE_LITERAL("--no-build-details"),
      RULES_ELISP_NATIVE_LITERAL("--init-directory=") + init_dir.string(),
  };
  if (opts.module_assertions) {
    emacs_args.push_back(RULES_ELISP_NATIVE_LITERAL("--module-assertions"));
  }

  ABSL_ASSIGN_OR_RETURN(const std::vector<NativeString> load_path_args,
                        LoadPathArgs(runfiles, opts.load_path));
  emacs_args.insert(emacs_args.end(), load_path_args.cbegin(),
                    load_path_args.cend());

  ABSL_ASSIGN_OR_RETURN(const FileName run_tst_elc,
                        runfiles.Resolve(RULES_ELISP_RUN_TST_ELC));
  emacs_args.push_back(RULES_ELISP_NATIVE_LITERAL("--load=") +
                       run_tst_elc.string());

  for (const NativeString& file : opts.load_files) {
    ABSL_ASSIGN_OR_RETURN(const std::string narrow,
                          ToNarrow(file, Encoding::kAscii));
    ABSL_ASSIGN_OR_RETURN(const FileName abs_name, runfiles.Resolve(narrow));
    ABSL_ASSIGN_OR_RETURN(const NativeString quoted,
                          QuoteArg(abs_name.string()));
    emacs_args.push_back(RULES_ELISP_NATIVE_LITERAL("--test-source=") + quoted);
  }
  for (const NativeString& test : opts.skip_tests) {
    ABSL_ASSIGN_OR_RETURN(const NativeString quoted, QuoteArg(test));
    emacs_args.push_back(RULES_ELISP_NATIVE_LITERAL("--skip-test=") + quoted);
  }
  for (const NativeString& tag : opts.skip_tags) {
    ABSL_ASSIGN_OR_RETURN(const NativeString quoted, QuoteArg(tag));
    emacs_args.push_back(RULES_ELISP_NATIVE_LITERAL("--skip-tag=") + quoted);
  }

  ABSL_ASSIGN_OR_RETURN(Environment env, runfiles.Environ());
  env.Merge(std::move(orig_env));

  // We need this, otherwise Emacs doesn’t correctly decode its command-line
  // arguments.  Bazel starting with version 10 will set it,
  // cf. https://github.com/bazelbuild/bazel/pull/25801.
  // TODO: Remove once we drop support for Bazel 9 and below.
  env.Add(RULES_ELISP_NATIVE_LITERAL("LC_CTYPE"),
          RULES_ELISP_NATIVE_LITERAL("C.UTF-8"));

  // Before Bazel 9.4, Bazel doesn’t set HOME in tests
  // (cf. https://github.com/bazelbuild/bazel/pull/31438), causing Emacs to use
  // the invoking user’s home directory for various purposes.  In the worst
  // case, tests might accidentally overwrite user data.  Work around this by
  // setting HOME to TEST_TMPDIR as recommended in
  // https://bazel.build/reference/test-encyclopedia#initial-conditions.
  // However, pass a flag to the Lisp test runner to restore the state of HOME
  // if necessary.  TODO: Remove this once we drop support for Bazel 9.4 and
  // below.
  if (env.Add(RULES_ELISP_NATIVE_LITERAL("HOME"), temp_dir.string())) {
    emacs_args.push_back(RULES_ELISP_NATIVE_LITERAL("--unset-home"));
  }

  emacs_args.push_back(RULES_ELISP_NATIVE_LITERAL("--"));

  if (!original_args.empty()) {
    original_args.remove_prefix(1);
    for (const NativeStringView arg : original_args) {
      ABSL_ASSIGN_OR_RETURN(const NativeString quoted, QuoteArg(arg));
      emacs_args.push_back(quoted);
    }
  }

  std::vector<FileName> inputs;
  std::vector<FileName> outputs;
  const NativeString report_file =
      env.Get(RULES_ELISP_NATIVE_LITERAL("XML_OUTPUT_FILE"));
  if (!report_file.empty()) {
    ABSL_ASSIGN_OR_RETURN(FileName file, FileName::FromString(report_file));
    outputs.push_back(std::move(file));
  }
  if (env.Get(RULES_ELISP_NATIVE_LITERAL("COVERAGE")) ==
      RULES_ELISP_NATIVE_LITERAL("1")) {
    const NativeString coverage_manifest =
        env.Get(RULES_ELISP_NATIVE_LITERAL("COVERAGE_MANIFEST"));
    if (!coverage_manifest.empty()) {
      ABSL_ASSIGN_OR_RETURN(FileName file,
                            FileName::FromString(coverage_manifest));
      ABSL_RETURN_IF_ERROR(FixCoverageManifest(file, runfiles));
      inputs.push_back(std::move(file));
    }
    const NativeString coverage_dir =
        env.Get(RULES_ELISP_NATIVE_LITERAL("COVERAGE_DIR"));
    if (!coverage_dir.empty()) {
      ABSL_ASSIGN_OR_RETURN(const FileName dir,
                            FileName::FromString(coverage_dir));
      ABSL_ASSIGN_OR_RETURN(
          FileName file,
          dir.Child(RULES_ELISP_NATIVE_LITERAL("emacs-lisp.dat")));
      outputs.push_back(std::move(file));
    }
  }

  ProcessOptions run_opts;
  if constexpr (kWindows) {
    // On Windows, the Bazel test runner doesn’t gracefully kill the test
    // process, see https://github.com/bazelbuild/bazel/issues/12684.  We work
    // around this by creating a new process group and sending CTRL + BREAK
    // slightly before Bazel kills us.
    const NativeString timeout_str =
        env.Get(RULES_ELISP_NATIVE_LITERAL("TEST_TIMEOUT"));
    if (!timeout_str.empty()) {
      ABSL_ASSIGN_OR_RETURN(const std::string narrow,
                            ToNarrow(timeout_str, Encoding::kAscii));
      std::uint64_t seconds;
      if (!absl::SimpleAtoi(narrow, &seconds)) {
        return absl::InvalidArgumentError(
            absl::StrFormat("Invalid TEST_TIMEOUT %s", timeout_str));
      }
      // Lower the timeout to account for infrastructure overhead.
      const absl::Duration timeout = absl::Seconds(seconds) - absl::Seconds(2);
      run_opts.deadline = absl::Now() + timeout;
    }
  }

  ABSL_ASSIGN_OR_RETURN(const ManifestFile manifest,
                        ManifestFile::Create(opts, inputs, outputs));

  std::vector<NativeString> final_args;
  manifest.AppendArgs(final_args);
  final_args.insert(final_args.end(), emacs_args.cbegin(), emacs_args.cend());

  const absl::StatusOr<int> result =
      RunProcess(emacs, final_args, env, run_opts);

  if (absl::IsDeadlineExceeded(result.status())) {
    LOG(INFO) << "waiting for Bazel to kill this process";
    // We want timeouts to be reflected as actual timeout results in Bazel, so
    // we force a Bazel-level timeout by sleeping for a long time.
    absl::SleepFor(absl::Seconds(20));
    // If Bazel hasn’t killed us, exit anyway.
    LOG(WARNING) << "Bazel failed to kill this process";
    return 0xFF;
  }
  return result;
}

[[noreturn]] void Main(const Options& opts,
                       absl::Span<const NativeStringView> original_args) {
  Exit(RunTest(opts, original_args));
}

}  // namespace rules_elisp
