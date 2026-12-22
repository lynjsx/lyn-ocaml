# Security

## What Lyn does

| | |
|---|---|
| Text in markup | is escaped; `javascript:` addresses become `about:blank` |
| Scripts | a Content-Security-Policy with a new nonce for each page |
| Server functions | need a guard; calls from other sites are refused; values are checked against the OCaml types |
| Endpoints and forms | a browser on another site can't change anything, unless `cross_site=true` |
| SQL | values go through `?` |
| Passwords | PBKDF2-SHA256, 600,000 rounds |
| Sessions | `HttpOnly`, `SameSite=Lax`, `Secure` behind HTTPS; only a hash is in the database |
| Errors | the visitor hears "Something went wrong", the log has the rest |
| Redirects | stay on the site, except `Response.redirect_away` |
| Requests | limits for size, time and number: [Settings](configuration.md) |
| Files in `public/` | nothing hidden, nothing outside of it |
| CSV | a cell that a spreadsheet would run as a formula gets a `'` |
| Studio, hot reloading | only in development, and only on the same computer; not through a tunnel or proxy that [says for whom it asks](studio.md#tunnels-and-proxies) |

`tests/test_security.mjs` in the repository of Lyn tries these.

## What you do

- Put the owner into the `WHERE`: a guard doesn't know whose row it is. See [Server functions](server-functions.md#is-it-theirs).
- Don't put into state, or give to a component, what the visitor may not know. See [Conditions](conditions.md#only-for-some-visitors).
- `html={...}` only with HTML that you made.
- `[@rate_limit]` on signing in, sending mail and everything that costs.
- `APP_KEY`, passwords and tokens in the environment, never in `lyn.json`.
- HTTPS, `HOSTS` and `TRUSTED_PROXIES` in front of visitors: [Running it for visitors](deploying.md).

## Headers of your own

```ocaml
(* ui/api/frame.lyno *)
[@endpoint "GET", "/api/private.txt"] [@auth]
let text () = Response.text "Only for you" |> Response.with_header "Cache-Control" "no-store"
```

## Something wrong in Lyn?

[SECURITY.md](../SECURITY.md) says how to report it.
