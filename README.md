# `doc-gen4`
Document Generator for Lean 4

## Usage
`doc-gen4` is easiest to use via its custom Lake facet. The currently recommended setup for
this is that you create a nested project for documentation building inside of your lake project.
To do this:
1. Create a subdirectory within your existing lake project called `docbuild`
2. Create a `lakefile.toml` within `docbuild` with the following content:
```toml
name = "docbuild"
reservoir = false
version = "0.1.0"
packagesDir = "../.lake/packages"

[[require]]
scope = "leanprover"
name = "doc-gen4"
# If you are developing against a release candidate or a stable version `v4.x`, replace `main` below by `v4.x`.
# If you do not use `main` keep in mind to update this field as you update your Lean version.
rev = "main"

[[require]]
name = "Your Library Name"
path = "../"
```
3. Run `lake update doc-gen4` within `docbuild` to pin `doc-gen4` and its dependencies to the chosen versions.
   IMPORTANT: If you depend on [mathlib4](https://github.com/leanprover-community/mathlib4) run
   `MATHLIB_NO_CACHE_ON_UPDATE=1 lake update doc-gen4` instead to mitigate a small issue in
   mathlib's caching mechanism for now.
4. If your parent project has dependencies you want to run `lake update YourLibraryName` within
  `docbuild` whenever you update the dependencies of your parent project.

After this setup step you can generate documentation for an entire library and all files imported
by that library using the following command within `docbuild`:
```
lake build YourLibraryName:docs
```
If you have multiple libraries you want to generate full documentation for:
```
lake build Test:docs YourLibraryName:docs
```

Note that `doc-gen4` currently always generates documentation for `Lean`, `Init`, `Lake` and `Std`
in addition to the provided targets.

The root of the built docs will be `docbuild/.lake/build/doc/index.html`.
However, due to the "Same Origin Policy", the generated website will be partially broken if you just
open the generated html files in your browser.  You need to serve them from a proper http server for
it to work. An easy way to do that is to run `python3 -m http.server` from the `docbuild/.lake/build/doc`
directory.

## Requirements to run `doc-gen4`
In order to compile itself `doc-gen4` requires:
- a Lean 4 or `elan` installation
- a C compiler if on Linux or MacOS (on Windows it will use Lean's built-in clang compiler)

Apart from this the only requirement for `lake build YourLibraryName:docs` to work is that your
target library builds, that is `lake build YourLibraryName` exits without an error. If this requirement
is not fulfilled, the documentation generation will fail and you will end up with
partial build artefacts in `docbuild/.lake/build/doc`. Note that `doc-gen4` is perfectly capable of
generating documentation for Lean code that contains `sorry`, just not for code
that doesn't compile.

If you are working on a project that only partially compiles but can't fix the
errors from the top of your head, you can try to remove `import`s of both the failing files
and all files that refer to the failing ones from your top level library file.
Like this you will end up with an incomplete documentation but at least working
documentation of your project.

Note that we do not recommend this approach and suggest to instead make sure your
projects always compile by using CI to prevent broken code from being added and `sorry`-ing
out things that you intend to complete later.

## Source locations

Source locations default to guessing the GitHub repo for the library, but different schemas can be used by setting the `DOCGEN_SRC` environment variable.  For
example, one can use links that open the local source file in VSCode by running lake with:
```
DOCGEN_SRC="vscode" lake ...
```

The different options are:

 * `DOCGEN_SRC="github"` infers the
   GitHub project for each library and uses source links to the GitHub source view.
   This is the default if `DOCGEN_SRC` is unset.
 * `DOCGEN_SRC="file"` creates references to local file references.
 * `DOCGEN_SRC="vscode"` creates [VSCode URLs](https://code.visualstudio.com/docs/editor/command-line#_opening-vs-code-with-urls) to local files.

## Disabling equations
Generation of equations for definitions is enabled by default, but can be disabled by setting the `DISABLE_EQUATIONS` environment variable to `1`.

## Documenting a project without its dependencies (interproject linking)
By default `doc-gen4` documents a library together with its whole import closure, so a project
built on top of a large dependency such as [mathlib4](https://github.com/leanprover-community/mathlib4)
generates the dependency's documentation too (often several GB). If the dependency already
publishes its own documentation, you can instead generate pages for *only your own* modules and
link every reference to the dependency out to its hosted docs, by setting these environment variables:

 * `DOCGEN_LOCAL_MODULE_ROOTS`: a comma-separated list of the top-level module namespaces that
   belong to your project, e.g. `MyProject` (or `MyProject,MyProjectTest`). Modules whose root is
   not in this list are treated as *external*: their pages are not generated.
 * `DOCGEN_DEPS_DOCS_URL`: the base URL of the dependency's documentation site, e.g.
   `https://leanprover-community.github.io/mathlib4_docs`. This is the fallback URL for every
   external module root.
 * `DOCGEN_DEPS_DOCS_URLS`: optional comma-separated per-root overrides of the form
   `Root=URL`, e.g. `Mathlib=https://.../mathlib4_docs,Batteries=https://.../batteries_docs`.
   This lets each dependency link to its own documentation site; list multiple roots separately
   when one dependency owns multiple top-level module namespaces.

With the local roots and either a fallback URL or per-root URLs set, references to a declaration in
an external module link into the corresponding site's `/find` resolver
(`…/find/?pattern=<declaration>#doc`), which looks the declaration up by name and is therefore robust
to the dependency's documentation being built from a slightly different revision than the one you
are linking against; module-level links point directly at the corresponding page. Per-root entries
take precedence over the fallback. Every external module root must have either a per-root entry or a
fallback URL; doc-gen4 reports an error instead of producing broken links when the configuration is
incomplete.

External modules are not analyzed either, which is most of the build time for a project on top of a
large dependency. Lake skips their per-module analysis (and the Lean core documentation, unless a core
root is listed as local), and a single `externals` step loads the environment once and records only
what linking and the tactics page need: each external module, its imports, the names of its
declarations, and its tactics. The same step deletes local modules whose source file no longer
exists, so a build directory kept between incremental builds does not go on listing them. Changing
any of these variables invalidates what was built under the old values.

Pages and search data left in the build directory by an earlier build in which a module was local
are omitted from the navigation bar and the search index once it is external, but they are not
deleted, so start from a clean build directory (or at least a clean `doc` directory) when you turn
interproject linking on for an existing build, to keep the old pages out of the published site.
Likewise, when several local libraries share a build directory, the tactics page shows the external
tactics as seen by whichever library was documented last: if the libraries extend the documentation
of the same external tactic differently, only one library's extensions appear.

When `DOCGEN_LOCAL_MODULE_ROOTS` is unset the behaviour is unchanged, i.e. the full import closure
is documented.

## How does `docs#Nat.add` from the Lean Zulip work?
If someone sends a message that contains `docs#Nat.add` on the Lean Zulip this will
automatically link to `Nat.add` from the `mathlib4` documentation. The way that this
feature is implemented is by linking to `/find` of generated documentation in the following way:
<https://example.com/path/to/docs/find/?pattern=Nat.add#doc> in the case of the `mathlib4`
documentation this ends up being to: <https://leanprover-community.github.io/mathlib4_docs/find/?pattern=Nat.add#doc>.
If you wish to provide a similar feature to `docs#Nat.add` from the Lean Zulip for your documentation,
this is the way to go.

## Development of doc-gen4
You can build docs using a modified `doc-gen4` as follows:  Replace the `doc-gen4` require from
docbuild with:
```
[[require]]
name = "doc-gen4"
path = "../../path/to/your/doc-gen4"
```

Note that if you modify the `.js` or `.css` files in `doc-gen4`, they won't necessarily be copied over when
you rebuild the documentation.  You can manually copy the changes to the `docbuild/.lake/build/doc` directory to make
sure the changes appear, or just do a full recompilation (`lake clean` and `lake build` inside the `doc-gen4`
directory.)
