# Contributing to OWL

OWL is a local-first accounting system: *accounting you can explain*, from
evidence to numbers. Thanks for considering a contribution.

## What is welcome

OWL is currently developed by a single maintainer, and its design direction
is deliberately held in one place.

- **Small fixes are welcome as pull requests**: bug fixes, documentation
  corrections, test additions, and small, self-contained improvements.
- **Discuss large changes first**, in an issue, before writing code. That
  includes new features, architecture or layering changes, the on-disk data
  format, cryptography, identity, membership or sync, accounting, tax or
  statutory-retention rules, dependency or toolchain changes, and anything
  that touches many files. A large pull request that arrives without prior
  discussion may be declined on direction alone, however good the code is.

Security vulnerabilities do not belong in public issues or pull requests.
See [SECURITY.md](SECURITY.md).

Issues and pull requests may be written in English or Japanese. The design
documents (`docs/`, `CLAUDE.md`) are in Japanese; commit messages are in
English.

## Before you start

Read [`CLAUDE.md`](CLAUDE.md), the development rules for this repository.
It is the authoritative statement of the architecture, layering, naming, and
testing conventions. The short version:

- The accounting core is Haskell; Rust components (`crates/hushway`,
  `crates/shittaka`) never make accounting, tax, or retention decisions and
  never receive plaintext books or keys.
- Layer discipline is enforced by tests: `Domain` knows no outer layer or
  IO, `Application.Command` does not import `Query`, and `Interface` touches
  infrastructure only through `Infrastructure.OpenBook`.
- No partial functions, no dummy values where none exists, zero compiler
  warnings (`-Werror` is on).
- User-facing strings live in the message catalogues (`messages/`, English
  and Japanese), never as literals in the presentation layer.
- Legal values (retention periods, transitional measures, and the like) are
  registered as versioned rules with primary sources, never hard-coded from
  commentary.
- Planning terms (phase numbers, tracker IDs) never appear in source code,
  comments, test names, or file names. Reference requirement IDs, invariant
  IDs, and design sections instead.

## Development setup

You need:

- GHC 9.14.1 and cabal 3.18.2.0 (via [ghcup](https://www.haskell.org/ghcup/))
- Rust 1.100.1 (pinned by `crates/rust-toolchain.toml`), with
  [cargo-nextest](https://nexte.st/)
- [just](https://github.com/casey/just)
- fourmolu, for the Haskell formatting check in `just lint`
- Python 3, for the checkers under `ci/`

Toolchain versions are pinned on purpose. Do not change them in a pull
request without prior discussion.

```sh
just build   # build owl, hushway, and shittaka
just test    # run the Haskell and Rust test suites
just lint    # formatting, clippy, and the repository checkers
just ci      # lint + test + benchmarks, as in CI (slow)
```

`just e2e` additionally runs the two- and ten-device container tests and
needs Docker.

## Branch policy

`main` is the only long-lived branch: the public branch and the
integration branch in one. It is kept buildable, with tests passing;
known-broken intermediate states do not land on it. Work that cannot land
in small, complete steps belongs on a short-lived topic branch until it
can.

- External contributions arrive as pull requests against `main`, from a
  fork. The maintainer may push small, complete changes directly.
- Releases are tagged from `main`. Users should use a tagged release;
  the tip of `main` is a development snapshot. While OWL is pre-1.0,
  `main` may contain breaking changes, including to the on-disk data
  format, and a ledger created with a snapshot build may not open in
  later versions.
- There is no `develop` branch. A `release/*` or `hotfix/*` branch is
  created only when a released version needs stabilising or fixing; it
  is short-lived, its fixes are also applied to `main`, and it is
  deleted afterwards.
- History on `main` is linear. Pull requests are **squash-merged** by
  default, so every commit on `main` is a unit that passed CI as merged
  and can be reverted in one step. A pull request whose commit series is
  itself the explanation — each commit complete, building, and passing
  tests on its own — may be **rebase-merged** instead, at the
  maintainer's judgement. Merge commits are not used.
- Never force-push `main` or a `release/*` / `hotfix/*` branch. Your own
  pull-request branch may be rewritten with `--force-with-lease` to keep
  its commits clean. Merged branches are deleted.

## Making a change

1. Branch from `main`, keep the branch short-lived, and keep the pull
   request to one purpose. Split unrelated changes into separate pull
   requests.
2. Write tests for the change, including failure cases. A fix without a
   test that fails before it and passes after it will usually be sent back.
3. Run `just lint` and `just test` before pushing. Do not ask for review
   with red CI.
4. Update the design documents when behaviour or specification changes.
   The maintainer may handle the tracker and changelog entries.
5. Never commit secrets, recovery codes, real ledger data, evidence
   originals, or personal information. Use synthetic data in tests and
   examples.

## Commits

Commit messages are [gitmoji](https://gitmoji.dev/) plus English, in the
imperative mood, explaining what changed and why:

```text
🔒️ Refuse to record with a superseded key
```

### Developer Certificate of Origin

Every commit must carry a `Signed-off-by` trailer certifying the
[Developer Certificate of Origin 1.1](https://developercertificate.org/):
that you wrote the contribution or otherwise have the right to submit it
under the project's licence. Add it with:

```sh
git commit -s
```

Use your real name and a reachable email address. If you forgot on earlier
commits, `git rebase --signoff main` adds the trailer to each of them.
Automated dependency-update commits by Dependabot are exempt; the
maintainer reviews and merges those.

By submitting a contribution, you agree that it is licensed under the
[Apache License 2.0](LICENSE), the same licence as the project (Apache-2.0
section 5). Only submit code you have the right to contribute: if your
employer may hold rights in your work, make sure you are authorised before
submitting. Do not submit code copied from sources whose licence is
incompatible with Apache-2.0, and do not submit generated code you cannot
explain and stand behind as your own contribution.

## Review

The maintainer reviews every pull request. Expect questions about
invariants: a fix must not break another invariant, and related quantities
must stay one coherent state rather than being patched locally. Review may
ask you to split the change, add tests, or rework the approach. Response
times are best-effort; OWL is maintained alongside other work.

Thank you for helping make accounting explainable.
