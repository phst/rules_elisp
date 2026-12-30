// Copyright 2022, 2025, 2026 Google LLC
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
	"testing"

	"github.com/bazel-contrib/bazel-gazelle/v2/config"
	"github.com/bazel-contrib/bazel-gazelle/v2/label"
	"github.com/bazel-contrib/bazel-gazelle/v2/language"
	"github.com/bazel-contrib/bazel-gazelle/v2/resolve"
	"github.com/bazel-contrib/bazel-gazelle/v2/rule"
	"github.com/bazel-contrib/bazel-gazelle/v2/testtools"
	"github.com/bazelbuild/bazel-gazelle/repo"
	"github.com/google/go-cmp/cmp"

	"github.com/phst/rules_elisp/gazelle/elisp"
)

func TestResolve(t *testing.T) {
	resolver := new(resolve.Configurer)
	type resolverLang interface {
		language.Language
		config.Configurer
		resolve.Resolver
		resolve.Indexer
	}
	lang := elisp.NewV2().(resolverLang)
	cfg := testtools.NewTestConfig(t, []config.Configurer{resolver}, []language.Language{lang}, nil)
	build, err := rule.LoadData("pkg/BUILD", "pkg", []byte(`
elisp_library(
    name = "lib",
    srcs = ["lib.el"],
    load_path = ["."],
)
`))
	if err != nil {
		t.Fatal(err)
	}
	if len(build.Rules) != 1 {
		t.Fatalf("got %d rules, want one", len(build.Rules))
	}
	configArgs := config.ConfigureArgs{
		Config: cfg,
		Rel:    "",
		File:   build,
	}
	if err := resolver.Configure(t.Context(), configArgs); err != nil {
		t.Fatal(err)
	}
	ix := resolve.NewRuleIndex(func(*rule.Rule, string) resolve.Indexer { return lang }, nil, nil)
	if err := ix.AddRule(t.Context(), cfg, build.Rules[0], build); err != nil {
		t.Fatal(err)
	}
	ix.Finish()
	rc, cleanup := repo.NewRemoteCache(nil)
	defer cleanup()
	testRule := rule.NewRule("elisp_test", "lib_test")
	imports := elisp.Imports{Requires: []elisp.Feature{"lib"}}
	lbl := label.New("", "pkg", "lib_test")

	resolveArgs := resolve.ResolveArgs{
		Config:      cfg,
		Index:       ix,
		Rule:        testRule,
		From:        lbl,
		RemoteCache: rc,
		Imports:     imports,
	}
	if err := lang.Resolve(t.Context(), resolveArgs); err != nil {
		t.Error(err)
	}

	got := testRule.AttrStrings("deps")
	want := []string{":lib"}
	if diff := cmp.Diff(got, want); diff != "" {
		t.Error("-got +want:\n", diff)
	}
}
