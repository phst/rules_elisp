# Copyright 2021, 2023-2026 Google LLC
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

.POSIX:
.PHONY: all generate check compdb coverage check-extra benchmark
.PHONY: clean install uninstall
.PHONY: MODULE.bazel.lock examples/ext/MODULE.bazel.lock
.PHONY: index.html elisp/private/generated.bzl
.PHONY: compile_commands.json
.SUFFIXES:

SHELL = /bin/sh

BAZEL ?= bazel
BAZELFLAGS =
GIT ?= git
EMACS ?= emacs
EMACSFLAGS =
SHELLCHECK ?= shellcheck
SHELLCHECKFLAGS =
HYPERFINE ?= hyperfine
HYPERFINEFLAGS =
GO = $(BAZEL) run $(BAZELFLAGS) -- @rules_go//go
ADDLICENSE = $(GO) tool addlicense
GOMODZIP = $(GO) tool gomodzip

all: MODULE.bazel.lock examples/ext/MODULE.bazel.lock
	$(BAZEL) build --norun_validations $(BAZELFLAGS) -- //...

MODULE.bazel.lock:
	$(BAZEL) mod graph > /dev/null

examples/ext/MODULE.bazel.lock:
	cd examples/ext && $(BAZEL) mod graph > /dev/null

.bcr/patches/strip.patch: MODULE.bazel
	mkdir -p /tmp/a /tmp/b
	cp -p $< /tmp/a/MODULE.bazel
	sed '/^## Development dependencies$$/,$$d' $< > /tmp/b/MODULE.bazel
	(cd /tmp && ! diff -u a/MODULE.bazel b/MODULE.bazel) > $@

index.html:
	$(BAZEL) build $(BAZELFLAGS) //docs:manual.html
	cp bazel-bin/docs/manual.html $@

elisp/private/generated.bzl:
	$(BAZEL) build $(BAZELFLAGS) //elisp/private:generated.expanded.bzl
	cp bazel-bin/elisp/private/generated.expanded.bzl $@

generate: compdb coverage

check: all check-extra
	./check.ps1

GENERATE_BAZELFLAGS = $(BAZELFLAGS) --lockfile_mode=off
COMPDB_BAZELFLAGS = $(GENERATE_BAZELFLAGS) --norun_validations \
  --features=-parse_headers --host_features=-parse_headers \
  --features=-header_modules --host_features=-header_modules \
  --features=-module_maps --host_features=-module_maps \
  --features=-use_module_maps --host_features=-use_module_maps \
  --features=-layering_check --host_features=-layering_check
COMPDB_EXCLUDE_ARGS = -isysroot __BAZEL_XCODE_SDKROOT__ \
  -F__BAZEL_ -fdebug-prefix-map=__BAZEL_
COVERAGE_BAZELFLAGS = $(GENERATE_BAZELFLAGS)
GENHTML ?= genhtml
GENHTMLFLAGS = --branch-coverage \
  --demangle-cpp='$(CPPFILT)' --demangle-cpp='--no-strip-underscore'
CPPFILT ?= c++filt

compdb: compile_commands.json

compile_commands.json:
	$(BAZEL) run $(COMPDB_BAZELFLAGS) \
	  -- @wolfd_bazel_compile_commands//:generate_compile_commands \
	  $(COMPDB_BAZELFLAGS:%=--extra_aquery_arg=%) \
	  $(COMPDB_EXCLUDE_ARGS:%=--exclude_compile_arg=%)

coverage:
	$(BAZEL) coverage --combined_report=lcov $(COVERAGE_BAZELFLAGS) -- //...
	$(GENHTML) --output-directory=coverage-report $(GENHTMLFLAGS) \
	  -- bazel-out/_coverage/_coverage_report.dat

check-extra:
        # We don’t want any Python or Go rules in the public packages, as our
        # users would have to depend on the Python or Go rules then as well.
	! $(GIT) grep -I -r -E -n -e '@rules_(python|go)' -- elisp emacs
        # Restrict loaded Starlark files in public packages to well-known
        # official repositories to avoid dependency creep.
	! $(GIT) grep -I -r -E -n -e '^load\("@' \
	  --and --not -e '@(bazel_tools|bazel_skylib|protobuf|rules_cc)//' \
	  -- elisp emacs
        # Find BUILD files without default visibility.  See
        # https://opensource.google/documentation/reference/thirdparty/new_license_rules#new_requirements.
	! $(GIT) grep -I -r -F -L \
	  -e 'default_visibility = ["//visibility:private"]' \
	  -- '*/BUILD' '*/BUILD.bazel'
        # Find Starlark files without visibility declaration.
	! $(GIT) grep -I -r -E -L -e '^visibility\(' -- '*.bzl'
        # Find BUILD files without correct license declaration.
	! $(GIT) grep -I -r -F -L -e 'default_package_metadata' \
	  -- '*/BUILD' '*/BUILD.bazel'
	! $(GIT) grep -I -r -E -L -e '^licenses\(\["notice"\]\)' \
	  -- '*/BUILD' '*/BUILD.bazel'
        # Find BUILD files without correct features.
	! $(GIT) grep -I -r -F -L -e 'features = PACKAGE_FEATURES' \
	  -- '*/BUILD' '*/BUILD.bazel' ':^/examples/ext/'
	$(GIT) grep -I -r -E -l -z -e '^#!/' -- ':^*.ps1' | \
	  xargs -t -r -0 -- $(SHELLCHECK) $(SHELLCHECKFLAGS) --
        # Find files without license headers.
	$(ADDLICENSE) --check --ignore='.dir-locals.el'  \
	  --ignore='index.html' --ignore='coverage-report/**' -- .
        # Attempt to create a Go module archive; see
        # https://go.dev/ref/mod#zip-files.  This detects issues that prevent
        # https://pkg.go.dev/ from updating.
	$(GOMODZIP) v0.0.0 --output=mod.tmp.zip
	rm mod.tmp.zip
        # Check that MODULE.bazel files are ASCII-only.
        # FIXME: Remove this check once
        # https://github.com/bazelbuild/continuous-integration/pull/2981 is
        # released on Bazel-CI.
	! LC_ALL=C $(GIT) grep -E '[^ -~]' -- ':(glob)**/MODULE.bazel'

BENCHMARK_BAZELFLAGS = $(BAZELFLAGS) --lockfile_mode=off --compilation_mode=opt

benchmark:
	$(HYPERFINE) --shell=none --warmup=5 \
	  --setup='$(BAZEL) build $(BENCHMARK_BAZELFLAGS) -- //tests:empty' \
	  $(HYPERFINEFLAGS) -- \
	  '$(BAZEL) run $(BENCHMARK_BAZELFLAGS) -- //tests:empty' \
	  './bazel-bin/tests/empty' \
	  '$(EMACS) -Q -batch $(EMACSFLAGS) -l bazel-bin/tests/empty.elc'

clean:
	$(BAZEL) clean

prefix = /usr/local
datarootdir = $(prefix)/share
infodir = $(datarootdir)/info
INSTALL ?= install
INSTALL_PROGRAM = $(INSTALL)
INSTALL_DATA = $(INSTALL) -m 644
INSTALL_BAZELFLAGS = --config=release $(BAZELFLAGS)

install:
	$(BAZEL) build $(INSTALL_BAZELFLAGS) -- //docs:rules_elisp.info
	$(INSTALL) -d -- '$(infodir)'
	$(INSTALL_DATA) -- \
	  bazel-bin/docs/rules_elisp.info \
	  '$(infodir)/rules_elisp.info'
	install-info -- '$(infodir)/rules_elisp.info' '$(infodir)/dir'

uninstall:
	install-info --delete -- \
	  '$(infodir)/rules_elisp.info' '$(infodir)/dir'
	rm -- '$(infodir)/rules_elisp.info'
