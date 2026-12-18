// Copyright 2025, 2026 Philipp Stephani
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

package elisp

import (
	"fmt"

	"github.com/bazel-contrib/bazel-gazelle/v2/config"
)

type extension struct {
	generateProto bool
}

func initExtension(c *config.Config) (*extension, error) {
	ext, err := getExtension(c)
	if ext == nil {
		ext = &extension{
			generateProto: true,
		}
	}
	ext = ext.clone()
	c.Exts["elisp"] = ext
	return ext, err
}

func getExtension(c *config.Config) (*extension, error) {
	switch ext := c.Exts["elisp"].(type) {
	case nil:
		return nil, nil
	case *extension:
		return ext, nil
	default:
		return nil, fmt.Errorf("invalid extension of type %T in configuration", ext)
	}
}

func (e *extension) clone() *extension {
	r := *e
	return &r
}
