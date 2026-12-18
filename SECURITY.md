# Security policy

## Reporting a vulnerability

Please report security problems privately, not in a public issue or pull request: **Security** tab of this
repository on GitHub > **Report a vulnerability**. Include the version or commit, and a small `.lyno` app that shows it.

## Supported versions

Lyn OCaml is before 1.0. Fixes go into the latest release and the `main` branch.

## Scope

The compiler, the server, the browser runtime (`runtime/`), the `lyno` command, Studio and the admin pages.

What Lyn does, and what an app has to do itself, is in [docs/security.md](docs/security.md). `tests/test_security.mjs`
tries it. Nobody outside of the project has reviewed the code yet.
