# Releasing Predoc

Predoc releases are prepared locally, built by GitHub Actions and then
published from the draft GitHub release created by the release workflow.

The commands below use `0.2.6` as an example Predoc version. Substitute the
version required for the release being prepared.

## 1. Check the Development Branch

Ensure all intended changes have been committed and push `master`:

```console
$ git status
$ git push origin master
```

Wait for the test workflow on GitHub Actions to pass before preparing the
release commit.

## 2. Prepare the Release Commit

Read the Unreleased section of `CHANGELOG.md` and choose the version from the
changes it lists: a patch-level version such as 0.2.7 for fixes and a
minor-level version such as 0.3.0 for new behaviour. Edit the section until it
describes the release.

Pass the Predoc version without its `v` prefix to the version script and then
to the prepare script:

```console
$ wattle res/tools/version.wattle 0.2.6
$ wattle res/tools/prepare-release.wattle 0.2.6
```

The version script updates `info.edn`, the Predoc manpage sources and the
generated mdoc manpages, and replaces the Unreleased heading of `CHANGELOG.md`
with the version and the date. It stops before writing anything if
`CHANGELOG.md` has no Unreleased section.

The prepare script rebuilds the browser demo in `pages/predoc` and points
`pages/index.html` at it, then checks it with `res/tools/wasm-smoke.mjs`, which
needs Node. It runs after the version script so that the demo reports the
release's version. The release deploys the `pages` directory from the tag, so
the demo must be in the release commit. Review and test the result:

```console
$ git diff
$ git diff --check
$ wattle test
```

To check the demo in a browser, serve the `pages` directory, open
<http://localhost:8000/> and stop the server when finished:

```console
$ python3 -m http.server --directory pages 8000
```

Stage only the files the two scripts changed. Do not accidentally include a
locally built `predoc` executable or other unrelated files:

```console
$ git add info.edn CHANGELOG.md man/man1/predoc.1 man/man1/predoc.1.predoc
$ git add man/man7/predoc.7 man/man7/predoc.7.predoc
$ git add pages/index.html pages/predoc
$ git commit -m "Prepare for v0.2.6 release"
$ git push origin master
```

Wait for the test workflow to pass again.

## 3. Tag the Release

Predoc uses lightweight Git tags. Add the `v` prefix when creating the tag:

```console
$ git tag v0.2.6
$ git push origin v0.2.6
```

## 4. Build the Release Archives

Run the `release` workflow with the tag as its version input:

```console
$ gh workflow run release.yml -f version=v0.2.6
```

Alternatively, open GitHub Actions, select the `release` workflow, choose
**Run workflow**, and enter `v0.2.6`.

The workflow checks out the tag, runs the tests, builds archives for the
supported platforms and creates a draft GitHub release containing those
archives, with the release's section of `CHANGELOG.md` as its notes. Each
entry is joined onto one line, because GitHub keeps the line breaks of a
release's notes and `CHANGELOG.md` is wrapped to 80 columns. The workflow fails
if `CHANGELOG.md` has no section for the version. When the
workflow succeeds, review the draft release and publish it.

## 5. Return to Development

After publishing the release, reset the source version to `DEVEL`:

```console
$ wattle res/tools/version.wattle DEVEL
```

This updates `info.edn`, the manpage sources and the generated manpages again,
and adds an empty Unreleased section to `CHANGELOG.md`.

Commit the reset and push `master`:

```console
$ git add info.edn CHANGELOG.md man/man1/predoc.1 man/man1/predoc.1.predoc
$ git add man/man7/predoc.7 man/man7/predoc.7.predoc
$ git commit -m "Reset version to DEVEL"
$ git push origin master
```

From then on, each change worth recording adds an entry to the Unreleased
section of `CHANGELOG.md`.

## Updating the Website Between Releases

The release workflow deploys the website in `pages` from the tag. To deploy a
change to `pages` before the next release, such as a rebuilt demo, commit and
push it, then run the `pages` workflow with the ref to deploy:

```console
$ gh workflow run pages.yml -f ref=master
```
