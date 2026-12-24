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
| Errors | the visitor hears "Something went wrong", the log has the rest; what it was is shown only while you develop, and only on [this computer](#this-computer), without passwords and keys |
| Redirects | stay on the site, except `Response.redirect_away`; what isn't ASCII in the address is percent-encoded |
| Requests | limits for size, time and number: [Settings](configuration.md) |
| Files in `public/` | nothing hidden, nothing outside of it |
| CSV | a cell that a spreadsheet would run as a formula gets a `'` |
| Studio, hot reloading | only in development, and only on [this computer](#this-computer) |

`tests/test_security.mjs` in the repository of Lyn tries these.

## This computer

Studio without a guard, what an error was, hot reloading, the Admin Console when nothing else decides who gets in (no
`LYN_ADMIN_PASSWORD`, no `Admin.authenticate`, no `Admin.protect`), and the console's quick sign-in are only for a
browser on the computer that runs `lyno serve`. A connection from 127.0.0.1 isn't enough for that: a tunnel (ngrok,
cloudflared) or a reverse proxy runs on this computer too, and connects from 127.0.0.1 for a visitor anywhere. So a
request is from this computer when

- the connection comes from 127.0.0.0/8 or ::1 (the address that connected, never one that `TRUSTED_PROXIES` took from a
  header), and
- every address in `X-Forwarded-For`, `X-Real-IP`, `CF-Connecting-IP`, `True-Client-IP`, `X-Client-IP`,
  `X-Cluster-Client-IP`, `Fly-Client-IP` and `Forwarded` (`for=`) is one of those too, in every line of them and under
  every spelling (`X_Forwarded_For`, `X.Forwarded.For`); `unknown`, a hidden name or anything that isn't an address
  counts as elsewhere, and
- `X-Forwarded-Host`, when it is sent, is a name of this computer or the `Host` itself, and `host=` in `Forwarded` too, and
- a proxy that says it passed the request on (`Via`, `X-Forwarded-Proto` and the like) also says for which address.

A proxy on this computer that passes on only loopback addresses (`X-Forwarded-For: 127.0.0.1`) is fine. The refusal says
which header gave the visitor away.

The quick sign-in also wants the page opened at `localhost`, `*.localhost` or a loopback address (a name in
`LYN_ADMIN_HOSTS` may be a tunnel's). Its session is marked: it works only from this computer, and ends when a password,
an authenticator or a guard is set.

What passes on no address can't be told from a browser here: a raw TCP forward (`ssh -R`, `ngrok tcp`, a router's port
forward) and a proxy that doesn't send `X-Forwarded-For` (nginx with only `proxy_pass`). Don't forward the port of
`lyno serve`. A proxy of your own on this computer has to keep the `Host` (nginx `proxy_set_header Host $host;`, Apache
`ProxyPreserveHost On`) and send `X-Forwarded-For`.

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
