#!/bin/sh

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

# Test syntactic validity of MODULE.bazel files.

set -Cefux

for mod
do
    # The BCR scripts perform regular expression matching on the module
    # directive,
    # cf. https://github.com/bazel-contrib/publish-to-bcr/blob/v1.7.0/src/domain/module-file.ts#L58.
    # Therefore, it cannot be too complex, in particular, it may not contain any
    # embedded parentheses, even in comments.
    if sed -e '1,/^module($/d' -e '/^)$/,$d' -- "${mod:?}" | grep '[()#]'
    then
        echo "Module file ${mod} is invalid"
        exit 1
    fi
done
