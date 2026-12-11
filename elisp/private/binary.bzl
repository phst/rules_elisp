# Copyright 2020-2026 Google LLC
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     https://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

"""Shared implementation details for the `bazel_binary` and `bazel_test`
rules."""

load("@bazel_skylib//lib:collections.bzl", "collections")
load("//elisp/common:elisp_info.bzl", "EmacsLispInfo")
load(":cc_launcher.bzl", "cc_launcher")
load(":cc_literals.bzl", "cc_string", "cc_strings")
load(":compile.bzl", "compile")
load(":filenames.bzl", "check_relative_filename", "runfile_location")

visibility("//elisp")

def binary(ctx, *, srcs, tags, defines):
    """Shared implementation for the “elisp_binary” and “elisp_test” rules.

    The rule should define a “_launcher_srcs” attribute containing the main C++
    program source file.

    Args:
      ctx: rule context
      srcs: list of File objects denoting the source files to load
      tags: list of strings with additional rule-specific tags
      defines: a list of rule-specific preprocessor definitions

    Returns:
      a pair (executable, runfiles) containing the compiled binary and the
          runfiles it needs.
    """
    default_info, elisp_info = compile(
        ctx = ctx,
        srcs = srcs,
        deps = [(d[DefaultInfo], d[EmacsLispInfo]) for d in ctx.attr.deps],
        load_path = [],
        data = ctx.files.data,
        runfiles_targets = ctx.attr.deps + ctx.attr.data,
        tags = ctx.attr.tags,
        fatal_warnings = ctx.attr.fatal_warnings,
    )
    toolchain = ctx.toolchains[Label("//elisp:toolchain_type")]
    emacs = toolchain.emacs[DefaultInfo]

    # Only pass in data files when needed.
    data_files_for_manifest = (
        default_info.default_runfiles.files.to_list() if toolchain.wrap else []
    )

    # If we’re supposed to generate coverage information, use source files in
    # addition to compiled files because we can’t instrument compiled files for
    # coverage.  We ignore ctx.coverage_instrumented because that doesn’t work
    # here: it assumes that coverage is generated during compilation, but we can
    # generate coverage information only at runtime.  Bazel’s coverage support
    # isn’t really documented; some information is available at
    # https://bazel.build/contribute/codebase#coverage-collection and in the
    # source code comments of the file
    # https://github.com/bazelbuild/bazel/blob/9.3.2/src/main/java/com/google/devtools/build/lib/bazel/coverage/CoverageReportActionBuilder.java.
    # When runtime coverage support is enabled, Bazel writes a list of filenames
    # that are covered by --instrumentation_filter to a text file whose filename
    # is in COVERAGE_MANIFEST.  The test runner then parses that file and only
    # instruments the files that should be instrumented.  This saves time and
    # increases robustness.  Because we might load some combination of source
    # and compiled files, always supply both files at runtime.
    transitive_files = (
        depset(transitive = [
            elisp_info.transitive_source_files,
            elisp_info.transitive_compiled_files,
        ]) if ctx.configuration.coverage_enabled else elisp_info.transitive_compiled_files
    )

    # When collecting coverage information, the ERT test runner needs a way to
    # determine whether or not to instrument a file.  In particular, we should
    # avoid instrumenting files that are part of Emacs, because instrumenting
    # them often causes spurious errors and likely makes the run much slower.
    # To distinguish between files to instrument and other files, we employ the
    # following trick: For each file to be instrumented, we create an adjacent
    # symbolic link with the same name, but a magic “.instrument” extension.
    # The test runner can then use the presence of these links to make the
    # decision.  The type and target of the file is actually irrelevant;
    # creating a symbolic link is just the easiest approach because we can use
    # Bazel’s “root_symlinks” feature.  We could rely solely on the
    # COVERAGE_MANIFEST file (see above), however, that would increase the
    # complexity of the test runner because it would have to find the correct
    # compiled file for each source file.  Using the magic extension allows us
    # to use the ‘load-suffixes’ variable for this purpose.
    links = {
        runfile_location(ctx, src) + ".instrument": src
        for src in elisp_info.transitive_source_files.to_list()
    } if ctx.configuration.coverage_enabled else {}

    # We use a C++ launcher because the C++ toolchain framework exposes
    # individual actions (unlike Python), and the runfiles implementation
    # doesn’t have bugs (unlike Go).  We use raw strings to minimize the risk
    # of misinterpreting special characters in a filename.
    # check_relative_filename should already reject all special characters, but
    # better be sure.
    executable, launcher_runfiles = cc_launcher(
        ctx,
        defines = [
            "RULES_ELISP_WRAPPER=" + cc_string(runfile_location(ctx, emacs.files_to_run.executable)),
            "RULES_ELISP_MODE=rules_elisp::ToolchainMode::" + ("kWrap" if toolchain.wrap else "kDirect"),
            "RULES_ELISP_TAGS=" + cc_strings(collections.uniq(ctx.attr.tags + tags)),
            "RULES_ELISP_LOAD_PATH=" + cc_strings([
                check_relative_filename(dir.for_runfiles)
                for dir in elisp_info.transitive_load_path.to_list()
            ]),
            "RULES_ELISP_LOAD_FILES=" + cc_strings([
                runfile_location(ctx, src)
                for src in elisp_info.compiled_files
            ]),
            "RULES_ELISP_DATA_FILES=" + cc_strings([
                runfile_location(ctx, file)
                for file in data_files_for_manifest
            ]),
        ] + defines,
    )
    bin_runfiles = ctx.runfiles(
        files = [emacs.files_to_run.executable] + elisp_info.compiled_files,
        transitive_files = depset(
            transitive = [transitive_files, default_info.default_runfiles.files],
        ),
        root_symlinks = links,
    )
    emacs_runfiles = emacs.default_runfiles
    runfiles = bin_runfiles.merge(emacs_runfiles).merge(launcher_runfiles).merge(default_info.default_runfiles)
    return executable, runfiles
