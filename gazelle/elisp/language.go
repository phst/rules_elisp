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

import (
	"context"
	"errors"
	"fmt"
	"strconv"

	"github.com/bazel-contrib/bazel-gazelle/v2/config"
	"github.com/bazel-contrib/bazel-gazelle/v2/label"
	"github.com/bazel-contrib/bazel-gazelle/v2/language"
	"github.com/bazel-contrib/bazel-gazelle/v2/rule"
)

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

func (elisp) KnownDirectives() []string { return []string{"elisp_generate_proto"} }

func (elisp) Configure(ctx context.Context, args config.ConfigureArgs) error {
	// We always rely on the imports index to write deps attributes.
	args.Config.IndexLibraries = true

	var errs []error
	ext, err := initExtension(args.Config)
	errs = append(errs, err)

	if args.File != nil {
		for _, d := range args.File.Directives {
			switch d.Key {
			case "elisp_generate_proto":
				b, err := strconv.ParseBool(d.Value)
				if err != nil {
					errs = append(errs, fmt.Errorf("%s: invalid value for %s directive: %s", args.File.Path, d.Key, err))
					break
				}
				ext.generateProto = b
			}
		}
	}
	return errors.Join(errs...)
}

func (elisp) Name() string { return "elisp" }

func (elisp) Kinds() []rule.KindInfo {
	return []rule.KindInfo{
		{
			Name:       "elisp_library",
			LoadedFrom: label.New(moduleName, "elisp", "elisp_library.bzl"),
			NonEmptyAttrs: map[string]bool{
				"srcs":      true,
				"outs":      true,
				"deps":      true,
				"load_path": true,
			},
			MergeableAttrs: map[string]bool{"srcs": true},
			ResolveAttrs:   map[string]bool{"deps": true},
		},
		{
			Name:          "elisp_proto_library",
			LoadedFrom:    label.New(moduleName, "elisp/proto", "elisp_proto_library.bzl"),
			NonEmptyAttrs: map[string]bool{"deps": true},
		},
		{
			Name:       "elisp_binary",
			LoadedFrom: label.New(moduleName, "elisp", "elisp_binary.bzl"),
			NonEmptyAttrs: map[string]bool{
				"src":  true,
				"deps": true,
			},
			ResolveAttrs: map[string]bool{"deps": true},
		},
		{
			Name:       "elisp_test",
			LoadedFrom: label.New(moduleName, "elisp", "elisp_test.bzl"),
			NonEmptyAttrs: map[string]bool{
				"srcs": true,
				"deps": true,
			},
			MergeableAttrs: map[string]bool{"srcs": true},
			ResolveAttrs:   map[string]bool{"deps": true},
		},
		{
			Name:          "elisp_manual",
			LoadedFrom:    label.New(moduleName, "elisp", "elisp_manual.bzl"),
			NonEmptyAttrs: map[string]bool{"src": true},
		},
	}
}

const moduleName = "rules_elisp"
