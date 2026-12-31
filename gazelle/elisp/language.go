// Copyright 2021-2026 Google LLC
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

// Package elisp implements Gazelle support for Emacs Lisp.  It generates and
// maintains elisp_library, elisp_proto_library, elisp_binary, and elisp_test
// rules from the rules_elisp repository.  See https://phst.eu/rules_elisp
// and https://github.com/bazel-contrib/bazel-gazelle/blob/master/extend.md.
package elisp

import "github.com/bazel-contrib/bazel-gazelle/v2/language"

// NewV2 returns a Gazelle language object for Emacs Lisp.  The name of the
// language is “elisp”.
//
// The returned [language.Language] also implements [language.Generator].  The
// [language.Generator.Generate] method populates the
// [language.GenerateResult.Imports] slice with [Imports] objects.
func NewV2() language.Language { return elisp{} }

type elisp struct{}

// NewLanguage always panics.
//
// Deprecated: Use [NewV2] instead.
func NewLanguage() language.Language {
	panic("use elisp.NewV2 instead")
}

func (elisp) Name() string { return "elisp" }
