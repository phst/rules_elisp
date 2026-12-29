# Copyright 2021-2026 Google LLC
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

load("@gazelle//:def.bzl", "gazelle", "gazelle_binary", "gazelle_generation_test")
load("//private:package_features.bzl", "PACKAGE_FEATURES")

package(
    default_package_metadata = ["//:package_metadata"],
    default_visibility = ["//visibility:private"],
    features = PACKAGE_FEATURES,
)

licenses(["notice"])

gazelle(
    name = "gazelle",
    gazelle = ":binary",
)

gazelle_binary(
    name = "binary",
    languages = ["//gazelle/elisp"],
)

gazelle_generation_test(
    name = "integration_test",
    size = "medium",
    timeout = "short",
    # Set GOCOVERDIR to avoid a warning message if coverage is enabled.
    # FIXME: File bug against rules_go about this issue.
    env = {"GOCOVERDIR": "/tmp"},
    gazelle_binary = ":binary",
    test_data = ["//gazelle/testdata"],
)
