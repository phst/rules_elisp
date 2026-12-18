// Copyright 2021, 2022, 2025, 2026 Google LLC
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
	"context"
	"errors"
	"fmt"
	"path"
	"strings"

	"github.com/bazel-contrib/bazel-gazelle/v2/label"
	"github.com/bazel-contrib/bazel-gazelle/v2/pathtools"
	"github.com/bazel-contrib/bazel-gazelle/v2/resolve"
	"github.com/bazel-contrib/bazel-gazelle/v2/rule"
)

var _ resolve.Indexer = elisp{}

// Imports implements [resolve.Indexer.Imports].  For an elisp_library rule, it
// returns the features that the source files likely provide.  It doesn’t
// actually parse the source files.
func (elisp) Imports(ctx context.Context, args resolve.ImportsArgs) (resolve.ImportsResult, error) {
	pkg := bazelPackage(args.File.Pkg)
	var provides []Feature
	var err error
	var r resolve.ImportsResult
	r.NotImportable = true
	switch args.Rule.Kind() {
	case "elisp_library":
		r.NotImportable = false
		provides, err = libraryProvides(pkg, args.Rule)
	case "elisp_proto_library":
		r.NotImportable = false
		provides = protoProvides(pkg, args.Rule)
	case "elisp_binary", "elisp_test", "elisp_manual":
		// Never provide any feature.
	default:
		// Don’t touch rules we don’t know about.
		return r, err
	}
	r.Imports = []resolve.ImportSpec{} // never nil
	for _, p := range provides {
		r.Imports = append(r.Imports, p.importSpec())
	}
	return r, err
}

func libraryProvides(pkg bazelPackage, r *rule.Rule) ([]Feature, error) {
	srcs := r.AttrStrings("srcs")
	load := loadPathFromAttr(r.AttrStrings("load_path"), pkg)
	var provides []Feature
	var errs []error
	for _, src := range srcs {
		lbl, err := label.Parse(src)
		if err != nil {
			errs = append(errs, fmt.Errorf("invalid source filename %q: %s", src, err))
			continue
		}
		src := srcFile(lbl.Abs("", string(pkg)))
		if !src.valid() {
			continue
		}
		feat := potentialProvides(src, load)
		provides = append(provides, feat...)
	}
	return provides, errors.Join(errs...)
}

// potentialProvides returns the features that the file might provide, assuming
// the load path is loadPath.
func potentialProvides(file sourceFile, loadPath loadPath) []Feature {
	var r []Feature
	for _, dir := range loadPath {
		feat := potentialProvide(file, dir)
		if !feat.valid() {
			// The source file is not within the load path element.
			continue
		}
		r = append(r, feat)
	}
	return r
}

// potentialProvide returns the name of the feature that the file might provide,
// assuming dir is a directory in the load path.  It returns the empty string if
// there is no such feature.
func potentialProvide(file sourceFile, dir loadDirectory) Feature {
	stem := file.stem()
	if dir == "." {
		return Feature(stem)
	}
	s := pathtools.TrimPrefix(stem, string(dir))
	if s == stem {
		return ""
	}
	return Feature(s)
}

func protoProvides(pkg bazelPackage, r *rule.Rule) []Feature {
	stem, ok := strings.CutSuffix(r.Name(), "_elisp_proto")
	if !ok || stem == "" {
		return nil
	}
	feat := Feature(path.Join(string(pkg), stem+".proto"))
	return []Feature{feat}
}
