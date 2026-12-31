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

package elisp

import (
	"context"
	"errors"
	"fmt"
	"strconv"

	"github.com/bazel-contrib/bazel-gazelle/v2/config"
)

var _ config.Configurer = elisp{}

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
