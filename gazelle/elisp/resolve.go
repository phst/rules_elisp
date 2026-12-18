// Copyright 2021, 2022, 2024, 2025 Google LLC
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

package elisp

import (
	"cmp"
	"context"
	"errors"
	"fmt"
	"slices"
	"sort"
	"strings"

	"github.com/bazel-contrib/bazel-gazelle/v2/config"
	"github.com/bazel-contrib/bazel-gazelle/v2/label"
	"github.com/bazel-contrib/bazel-gazelle/v2/resolve"
)

var _ resolve.Resolver = elisp{}

// Resolve implements [resolve.Resolver.Resolve].  It adds a deps attribute to
// args.Rule.  args.Imports should be an [Imports] object, and args.Index should
// contain mappings for the features in args.Imports.
func (elisp) Resolve(ctx context.Context, args resolve.ResolveArgs) error {
	if args.Rule.Kind() == "elisp_proto_library" {
		return nil
	}
	imp, ok := args.Imports.(Imports)
	if !ok {
		return nil
	}
	var deps []string
	var errs []error
	for _, feat := range imp.Requires {
		lbl, err := resolveFeature(ctx, args.Config, args.Index, args.From, feat)
		errs = append(errs, err)
		if lbl == label.NoLabel {
			errs = append(errs, fmt.Errorf("%s: no rule for required feature %s found", args.From, feat))
			continue
		}
		// Make the label relative to the current package if possible.
		lbl.Repo = cmp.Or(lbl.Repo, args.From.Repo)
		lbl = lbl.Rel(args.From.Repo, args.From.Pkg)
		deps = append(deps, lbl.String())
	}
	if len(deps) > 0 {
		sort.Strings(deps)
		args.Rule.SetAttr("deps", deps)
	} else {
		args.Rule.DelAttr("deps")
	}
	return errors.Join(errs...)
}

func resolveFeature(ctx context.Context, c *config.Config, ix *resolve.RuleIndex, from label.Label, feat Feature) (label.Label, error) {
	spec := feat.importSpec()
	if lbl, ok := resolve.FindRuleWithOverride(c, spec, "elisp"); ok && lbl != label.NoLabel {
		return lbl, nil
	}

	var errs []error

	res, err := ix.Find(ctx, c, spec, "elisp")
	if err != nil {
		return label.NoLabel, err
	}
	res = slices.DeleteFunc(res, func(r resolve.FindResult) bool {
		s := r.IsSelfImport(from)
		if s {
			errs = append(errs, fmt.Errorf("%s: ignoring self-import %s", from, r.Label))
		}
		return s
	})
	if len(res) == 0 {
		return label.NoLabel, errors.Join(errs...)
	}
	if len(res) > 1 {
		var s []string
		for _, r := range res {
			s = append(s, r.Label.String())
		}
		sort.Strings(s)
		errs = append(errs, fmt.Errorf("%s: multiple rules for required feature %s found: %s", from, feat, strings.Join(s, ", ")))
	}
	closest := slices.MinFunc(res, func(a, b resolve.FindResult) int {
		return cmp.Compare(distance(a.Label, from), distance(b.Label, from))
	})
	return closest.Label, errors.Join(errs...)
}

func distance(a, b label.Label) int {
	if a.Repo != b.Repo {
		return 2
	}
	if a.Pkg != b.Pkg {
		return 1
	}
	return 0
}
