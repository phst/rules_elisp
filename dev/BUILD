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

load("@bazel_skylib//:bzl_library.bzl", "bzl_library")
load("@buildifier//:rules.bzl", "buildifier", "buildifier_test")
load("@gazelle//:def.bzl", "DEFAULT_LANGUAGES", "gazelle", "gazelle_binary", "gazelle_test")
load("@rules_go//go:def.bzl", "TOOLS_NOGO", "nogo")
load("@rules_shell//shell:sh_test.bzl", "sh_test")
load("//private:package_features.bzl", "PACKAGE_FEATURES")

package(
    default_package_metadata = ["//:package_metadata"],
    default_visibility = ["//visibility:private"],
    features = PACKAGE_FEATURES,
)

licenses(["notice"])

buildifier(
    name = "buildifier",
    lint_mode = "warn",
    lint_warnings = ["all"],
)

buildifier_test(
    name = "buildifier_test",
    size = "medium",
    timeout = "short",
    exclude_patterns = [
        # Temporarily exclude this file while Buildifier and Gazelle disagree.
        # TODO: Remove the next line once
        # https://github.com/bazel-contrib/bazel-gazelle/pull/2527 has been
        # released to Gazelle.
        "./elisp/private/tools/BUILD",
    ],
    lint_mode = "warn",
    lint_warnings = ["all"],
    no_sandbox = True,
    # This test doesn’t work on Windows due to
    # https://github.com/keith/buildifier-prebuilt/issues/184.
    # TODO: Remove the next attribute once
    # https://github.com/keith/buildifier-prebuilt/issues/184 is fixed.
    target_compatible_with = select({
        "@platforms//os:windows": ["@platforms//:incompatible"],
        "//conditions:default": [],
    }),
    workspace = "//:MODULE.bazel",
)

nogo(
    name = "nogo",
    # FIXME: Reenable layering check once
    # https://github.com/bazel-contrib/rules_go/issues/4715 is fixed.
    features = ["-layering_check"],
    visibility = ["//visibility:public"],
    deps = TOOLS_NOGO,
)

gazelle(
    name = "gazelle",
    gazelle = ":gazelle_binary",
)

gazelle_test(
    name = "gazelle_test",
    size = "medium",
    timeout = "short",
    gazelle = ":gazelle_binary",
    workspace = "//:MODULE.bazel",
)

gazelle_binary(
    name = "gazelle_binary",
    # FIXME: Reenable layering check once
    # https://github.com/bazel-contrib/rules_go/issues/4715 is fixed.
    features = ["-layering_check"],
    languages = DEFAULT_LANGUAGES + [
        "//gazelle/elisp",
        "@bazel_skylib_gazelle_plugin//bzl",
        "@gazelle_cc//language/cc",
    ],
)

sh_test(
    name = "patch_test",
    size = "medium",
    timeout = "short",
    srcs = ["patch_test.sh"],
    data = [
        "//:MODULE.bazel",
        "//.bcr/patches",
    ],
    target_compatible_with = select({
        "@platforms//os:linux": [],
        "@platforms//os:macos": [],
        "//conditions:default": ["@platforms//:incompatible"],
    }),
)

sh_test(
    name = "module_test",
    size = "medium",
    timeout = "short",
    srcs = ["module_test.sh"],
    args = ["$(execpath //:MODULE.bazel)"],
    data = ["//:MODULE.bazel"],
    target_compatible_with = select({
        "@platforms//os:linux": [],
        "@platforms//os:macos": [],
        "//conditions:default": ["@platforms//:incompatible"],
    }),
)

bzl_library(
    name = "local_config",
    srcs = ["local_config.bzl"],
)
