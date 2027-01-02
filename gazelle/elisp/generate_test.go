// Copyright 2022, 2025-2027 Google LLC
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

package elisp_test

import (
	"path/filepath"
	"strings"
	"testing"

	"github.com/bazel-contrib/bazel-gazelle/v2/config"
	"github.com/bazel-contrib/bazel-gazelle/v2/language"
	"github.com/bazel-contrib/bazel-gazelle/v2/rule"
	"github.com/bazel-contrib/bazel-gazelle/v2/testtools"
	"github.com/bazel-contrib/buildtools/v10/build"
	"github.com/google/go-cmp/cmp"

	"github.com/phst/rules_elisp/gazelle/elisp"
)

func TestGenerate(t *testing.T) {
	dir, cleanup := testtools.CreateFiles(t, []testtools.FileSpec{
		{
			Path:    "MODULE.bazel",
			Content: `module(name = "test")`,
		},
		{
			Path:    "empty.el",
			Content: "",
		},
		{
			Path: "lib-1.el",
			Content: `
(require 'cl-lib)
(require 'lib-2)
(provide 'lib-1)
(provide 'foo)
`,
		},
		{
			Path: "lib-1-test.el",
			Content: `
(require 'lib-1)
(ert-deftest lib-1-test ())
(provide 'lib-1-test)
`,
		},
		{
			Path:    "my.proto",
			Content: "",
		},
		{
			Path:    "doc.org",
			Content: "",
		},
		{
			Path:    "subdir/lib-2.el",
			Content: `(provide 'lib-2)`,
		},
		{
			Path:    "a/b/lib-3.el",
			Content: `(provide 'b/lib-3)`,
		},
	})
	t.Cleanup(cleanup)

	type generatorLang interface {
		language.Language
		config.Configurer
		language.Generator
	}
	lang := elisp.NewV2().(generatorLang)

	for _, tc := range []struct {
		pkg     string
		files   []string
		want    language.GenerateResult
		wantErr string
	}{
		{
			pkg:   "",
			files: []string{"MODULE.bazel", "lib-1.el", "lib-1-test.el", "empty.el", "my.proto", "doc.org", "nonexisting.el"},
			want: language.GenerateResult{
				Gen: []*rule.Rule{
					newRule("elisp_manual", "doc", attr("src", "doc.org"), attr("out", "doc.texi")),
					newRule("elisp_library", "empty", stringList("srcs", "empty.el")),
					newRule("elisp_library", "lib_1", stringList("srcs", "lib-1.el")),
					newRule("elisp_test", "lib_1_test", stringList("srcs", "lib-1-test.el")),
					newRule("elisp_proto_library", "my_elisp_proto", stringList("deps", ":my_proto")),
				},
				Imports: []any{
					elisp.Imports{},
					elisp.Imports{},
					elisp.Imports{Requires: []elisp.Feature{"lib-2"}},
					elisp.Imports{Requires: []elisp.Feature{"lib-1"}},
					elisp.Imports{},
				},
			},
			wantErr: "nonexisting.el",
		},
		{
			pkg:   "subdir",
			files: []string{"lib-2.el"},
			want: language.GenerateResult{
				Gen: []*rule.Rule{
					newRule("elisp_library", "lib_2", stringList("srcs", "lib-2.el"), stringList("load_path", ".")),
				},
				Imports: []any{elisp.Imports{}},
			},
		},
		{
			pkg:   "a/b",
			files: []string{"lib-3.el"},
			want: language.GenerateResult{
				Gen: []*rule.Rule{
					newRule("elisp_library", "lib_3", stringList("srcs", "lib-3.el"), stringList("load_path", "/a")),
				},
				Imports: []any{elisp.Imports{}},
			},
		},
	} {
		t.Run(tc.pkg, func(t *testing.T) {
			cfg := testtools.NewTestConfig(t, nil, []language.Language{lang}, nil)
			cfgArgs := config.ConfigureArgs{
				Config: cfg,
				Rel:    tc.pkg,
				File:   nil,
			}
			if err := lang.Configure(t.Context(), cfgArgs); err != nil {
				t.Fatal(err)
			}
			genArgs := language.GenerateArgs{
				Config:       cfg,
				Dir:          filepath.Join(dir, filepath.FromSlash(tc.pkg)),
				Rel:          tc.pkg,
				RegularFiles: tc.files,
			}
			got, err := lang.Generate(t.Context(), genArgs)
			if diff := cmp.Diff(got, tc.want, cmp.Transformer("", transformRule)); diff != "" {
				t.Error("-got +want:\n", diff)
			}
			switch {
			case (err == nil) == (tc.wantErr == ""):
				// ok
			case err == nil && tc.wantErr != "":
				t.Errorf("got no error, want %q", tc.wantErr)
			case err != nil && tc.wantErr == "":
				t.Errorf("got error %q", err)
			case !strings.Contains(err.Error(), tc.wantErr):
				t.Errorf("got error %q, want %q", err, tc.wantErr)
			}
		})
	}
}

func newRule(kind, name string, attrs ...rule.KeyValue) *rule.Rule {
	r := rule.NewRule(kind, name)
	for _, a := range attrs {
		r.SetAttr(a.Key, a.Value)
	}
	return r
}

func attr(name string, value any) rule.KeyValue {
	return rule.KeyValue{Key: name, Value: value}
}

func stringList(name string, values ...string) rule.KeyValue {
	return attr(name, values)
}

func transformRule(r *rule.Rule) ruleInfo {
	i := ruleInfo{
		Kind:        r.Kind(),
		Name:        r.Name(),
		Args:        r.Args(),
		Attr:        make(map[string]build.Expr),
		PrivateAttr: make(map[string]any),
		Comments:    r.Comments(),
	}
	for _, k := range r.AttrKeys() {
		i.Attr[k] = r.Attr(k)
	}
	for _, k := range r.PrivateAttrKeys() {
		i.PrivateAttr[k] = r.PrivateAttr(k)
	}
	return i
}

type ruleInfo struct {
	Kind, Name  string
	Args        []build.Expr
	Attr        map[string]build.Expr
	PrivateAttr map[string]any
	Comments    []string
}
