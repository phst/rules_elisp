// Copyright 2026 Philipp Stephani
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

// Package main is a trivial wrapper for the addlicense program.  It’s used to
// test indirect runfiles.
package main

import (
	"log"
	"os"
	"os/exec"
	"slices"

	"github.com/bazelbuild/rules_go/go/runfiles"
)

func main() {
	log.SetFlags(log.Ldate | log.Ltime | log.Lmicroseconds | log.Llongfile)
	rf, err := runfiles.New()
	if err != nil {
		log.Fatal(err)
	}
	program, err := rf.Rlocation(addlicense)
	if err != nil {
		log.Fatal(err)
	}
	cmd := exec.Command(program, os.Args[1:]...)
	cmd.Env = slices.Concat(os.Environ(), rf.Env())
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr
	if err := cmd.Run(); err != nil {
		log.Fatal(err)
	}
}

var addlicense string // set by linker
