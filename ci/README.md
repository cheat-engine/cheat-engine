# CI

`build-windows.yml` is a GitHub Actions workflow that builds `cheatengine.lpi`
on a Windows runner with Lazarus 2.2.2 / FPC 3.2.2 — the versions the top-level
README asks for. It exists because `appveyor.yml` pins Lazarus 1.6.4 and fetches
it from dropbox links, so it is no longer a usable way to check that a change
still compiles.

It lives here rather than in `.github/workflows/` only because the automation
that wrote it cannot push into `.github/workflows/`. **To enable it, move the
file:**

```
git mv ci/build-windows.yml .github/workflows/build-windows.yml
git commit -m "Enable the Windows build workflow"
git push
```

Then run it from the repository's **Actions** tab (it also builds on every push
to `master` and `claude/*`).

The 64-bit job is the one that has to pass. The 32-bit job needs the i386 cross
compiler and is marked `continue-on-error`, so a cross-toolchain problem does not
read as a source error. Compiler errors and warnings are pulled out of the
`lazbuild` log into the job summary, and the built `.exe` is uploaded as an
artifact.
