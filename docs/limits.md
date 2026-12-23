# Limits

## One program, one database

- Live values, caches and rate limits are in the memory of one process. Don't start two for one app.
- SQLite writes one thing at a time. Reading isn't held up by it.
- OCaml runs one thread at a time here: pages, jobs and passwords share one processor. A check of a password takes a part of
  a second on purpose.
- 256 connections at once, if `MAX_CONNECTIONS` doesn't say more. A request is read into memory as a whole, so `MAX_BODY`
  times that is what it can take. JSON can take fifty times its size while it is read: without large files to receive, set
  `MAX_BODY` lower.
- A form has at most 1,000 fields, and 100 parts when it comes with files. The rest is left out.

## Not there

- HTTPS: put a proxy in front, see [Running it for visitors](deploying.md).
- A client for HTTP, so no sign-in with other services, no S3, no web hooks going out. Start `curl` from a job, or use a library of
  OCaml's.
- PostgreSQL and MySQL. WebSockets: pages ask every few seconds.
- Libraries from opam in an app: `lyno` compiles the app with OCaml's own library, `unix`, `threads` and Lyn.
- In an editor: suggestions, hover and jumping to a definition.
- Ready-made components.

## The language

- In the browser: [What works there, and where it differs](browser-code.md).
- A component can't have `object`, `new`, `let module` or `let*` in it, and `.mli` files aren't read.
- `state`, `context`, `live` and `call` stand at the start of a component.
- A component in markup that changes is made by the browser. It can't have a page's data of its own then: give it what it
  needs.
- What a function outside the component says in a condition isn't known to the server: [Conditions](conditions.md#only-for-some-visitors).

## Where it was tried

On macOS with OCaml 5.5 and on Ubuntu 24.04 with OCaml 4.14, in Chrome: [ci.yml](../.github/workflows/ci.yml) runs the
tests in `tests/` on both. Firefox, Safari and Windows weren't tried.
