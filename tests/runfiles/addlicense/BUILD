# Copyright 2026 Philipp Stephani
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

load("@rules_go//go:go_binary.bzl", "go_binary")
load("@rules_go//go:go_library.bzl", "go_library")
load("//private:package_features.bzl", "PACKAGE_FEATURES")

package(
    default_package_metadata = ["//:package_metadata"],
    default_testonly = True,
    default_visibility = ["//visibility:private"],
    features = PACKAGE_FEATURES,
)

licenses(["notice"])

go_binary(
    name = "addlicense",
    embed = [":lib"],
    visibility = ["//tests/runfiles:__pkg__"],
)

go_library(
    name = "lib",
    srcs = ["addlicense.go"],
    data = ["@com_github_google_addlicense//:addlicense"],
    importpath = "github.com/phst/rules_elisp/tests/runfiles/addlicense",
    x_defs = {"addlicense": "$(rlocationpath @com_github_google_addlicense//:addlicense)"},
    deps = ["@rules_go//go/runfiles"],
)
