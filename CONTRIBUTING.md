# Contributing to nova-cache

Bug reports, questions and pull requests are welcome. Use
[GitHub issues](https://github.com/Novavero-AI/nova-cache/issues) for bugs and
questions. Planned work is on the
[Nova roadmap](https://github.com/orgs/Novavero-AI/projects/1).

## Reporting a bug

Search the existing issues first. Include:

- the nova-cache version or commit, your operating system and your GHC
  version
- the smallest program, input or request that reproduces the problem
- the full error, and what you expected

If nova-cache reads or writes something differently from upstream Nix,
include the upstream version you compared against and what it does.

## Reporting a security issue

Do not open a public issue for a vulnerability. Report it privately through
[GitHub's vulnerability reporting](https://github.com/Novavero-AI/nova-cache/security/advisories/new).

## Submitting a pull request

Set up as [Building from source](README.md#building-from-source) describes,
then run the checks CI runs before you push:

```console
$ cabal build all -f server --enable-tests --ghc-options="-Werror"
$ cabal test -f server --enable-tests --ghc-options="-Werror"
$ git ls-files '*.hs' | xargs ormolu --mode check
$ hlint src test exe
```

CI uses ormolu 0.9.0.0 and hlint 3.10, and fails on hlint warnings but not
on suggestions.

- Keep each pull request to one change.
- Comments say what the code does and why. A reference to another
  project's source, which goes stale as that project changes, belongs in
  the commit message or pull request, not in a comment.
- CI builds and tests on Linux, macOS and Windows.
- C code in `cbits/` must compile with
  `gcc -std=c99 -Wall -Wextra -pedantic -Wconversion -Wsign-conversion -Werror`.
  CI also runs the bzip2 tests under ASan and UBSan.
- Give a new dependency PVP bounds, lower and upper.
- Keep files ASCII. CI checks `.hs`, `.c`, `.h`, `.cabal`, `.md`, `.nix` and
  `.sh` files.
- For a user-visible change, add a file to `changelog.d/` with one bullet: a
  bold summary sentence, then the reason.
- Pull requests are rebase-merged, so each commit lands on `main` as written.
  Write commit subjects as `Area: summary`, with an area such as `NAR`,
  `Server` or `CI`.

## Documentation

- Docs describe `main` as it is and link to the reference rather than
  repeat it. They carry no history, issue numbers or line numbers.
- CI runs the `console` blocks of the guides that
  [doc-pages.yml](.github/workflows/doc-pages.yml) lists, so the output shown
  under a command must match exactly.

## AI-assisted contributions

AI-assisted contributions are welcome. You are responsible for everything
you submit, however it was produced.

## License

By contributing, you agree that your contributions are licensed under the
[Apache License 2.0](LICENSE). If you add material copied from another
project, list it in [NOTICE](NOTICE) with its source and license.
