# Studio

http://127.0.0.1:8080/_lyn/studio, while `lyno serve` runs. It is the same page in every Lyn port:

| | |
|---|---|
| Overview | the app in numbers, the last build, `.env` (secrets masked; a click shows one), the cache's keys, and the services it calls |
| Routes & RPC | pages and endpoints with their guards, server functions with their parameters and who calls them; run one from here |
| Components | the component graph: props, what renders what, layouts, and who reads or writes each context |
| Auth & Middleware | the guards and middleware of each address, and signing in as any account of the app to see what it sees |
| Database | every table and its rows, a SQL box (only reading, unless you allow writing), the migrations, the queue's jobs |
| Activity | the channels of `Live.send` and what was sent, the scheduled tasks and how they went, and the mail |
| UI & Generator | components to add from Lyn's kit or from a GitHub repository, with a preview; a page with a table from a model (CRUD) |
| Profiler | the last 80 requests: time, SQL and its time, the answer, what went wrong; passwords and cookies are masked, and in the SQL each value whose column has a secret's name, or each text whose column can't be told (`INSERT INTO t VALUES (?)`: name the columns to see it) |
| Diagnostics | what `lyno check` says, and every file it read |

It has no password. That is why it is only there in development, and only for a browser on the same computer, not through a
tunnel or a proxy: [This computer](security.md#this-computer). The built program has no Studio. `lyno serve` writes what the compiler knows (pages, server functions, permissions,
the last build) into `.lyn-cache/studio.json` for it.

Looking changes nothing: Studio opens the database only to read, and runs no migration before you press **Run**. A statement in
the SQL box has 10 seconds, then it is stopped, a writing one too, and nothing of it is kept.

Look at **Routes & RPC** before you put an app online: `[@public]` stands beside everything that anybody may use.

### Activity: what the app does when nobody looks

**Live Hub** lists the channels that `Live.send` named since the program started, and the last 50 times. **Send** does what
`Live.send` does: every page with `live "orders" ...` asks again. A channel carries no data, so there is none to send.

**Schedules** lists every `[@schedule]` with when it runs next and how it went the last time. **Run now** runs one, due or not:

- in a process of its own, as nobody and without a request: a task that calls `exit` or crashes doesn't take the server
  along. What it sends to channels still reaches the pages. (With `DATABASE=:memory:` it runs in the server: another
  process wouldn't see that database.)
- it doesn't count as this minute's run, and a second **Run now** of a task that still runs is left out;
- one that takes longer than 30 seconds goes on, and its result is in the list later.

**Sent Mail** has the last mails the app sent or failed to send, with the text and the HTML as it looks. Links are listed
beside it to be copied; no script of a mail runs, and pictures from the web aren't loaded. Queued mail is there once its job
has run.

For these pages the last 50 mails (8 MB in all, 256 KB of each text) and each task's last run are kept for a day in
`.lyn-cache/studio`, which only your own account can open. Mail holds sign-in links and addresses, so nothing is kept in
production, by `lyno test`, on another computer than the one that ran `lyno serve`, or when nobody has opened Studio for 24
hours; then what was kept is deleted.

### A component's live demo

**Run the demo** on a component from GitHub runs that repository's code on your computer: whoever can push to it can
run code here. For a repository other than Lyn's own, the page asks before it loads the demo. Then:

- the component and its demo come from one commit, and a small app is made of them in a new folder of its own (in `TMPDIR`),
  which is removed afterwards;
- before it is compiled its source is read, and what it may name is a list: `List`, `String`, `Printf`, `Hashtbl` and the
  like, `Event`, `Browser`, `Page`, `Ui`, `Json`, `Validate`, and OCaml's everyday functions. A demo with `Sys`, `Unix`,
  `Sql`, `Obj`, `open_in`, `external` or a module of its own isn't built, and Studio says at which line;
- the system confines what compiles and draws it. The build may read the system's folders and OCaml's, and write in the
  demo's folder; the demo's program may read that folder and the system's libraries, and write nothing. Neither has a
  network, so they can't ask Studio or your app either. macOS has its sandbox for that, Linux needs Landlock (Linux
  5.13 or newer, x86-64 or ARM). Where there is no such thing, no demo is drawn and Studio says why;
- the build and the app run as processes of their own, never in your app's: with only what finds OCaml and lyn in their
  environment (`PATH`, `LANG`, OCaml's and opam's variables, `LYN_HOME`; no `.env`, no keys, no tokens), with that
  folder as their home, and without your app's open files;
- the app has 10 seconds to render the page and the build 2 minutes; either is stopped, with everything it started,
  when it takes longer, writes more than 5 MB or needs more than 2 GB of memory (4 GB to build). One that throws says what;
- one demo runs once at a time: a second click waits for the first. When your app stops or `lyno serve` starts it again,
  a demo that is still being made ends too, and its folder is removed (one that was killed can't do that: the next one
  removes what is older than an hour);
- the page is shown in a sandboxed frame (`sandbox="allow-scripts"`, without Studio's origin), and says the same in its
  own `Content-Security-Policy: sandbox allow-scripts; ...`, on errors too.

These are layers, not a container: a demo can still see the names of files and which programs your computer has, and a
mistake in the system's own sandbox would open it. Look at its code first (**Source** and **Demo**) when you don't know the
repository.

### A page from a table

**UI & Generator** writes a page that lists, searches, creates, edits and deletes the rows of a table. For a table that is there
it takes its columns: `NULL` stays empty, and a column that has a default needn't be filled in. The table needs a column
`id INTEGER PRIMARY KEY`. Left out, and named in a comment at the top of the page, are columns with a secret's name
(`password_hash`, `remember_token`, `api_key` ...), those that decide who may do what (`role`, `roles`, `is_admin`, `is_staff`,
`is_superuser`, `admin`, `permissions`), bytes, and names that aren't one for a field (`"unit price"`). A field
that you name yourself is taken as you name it. The page's functions ask for its own columns only, and save no others.
Whole numbers that a browser would round (past 9007199254740991, and every `BIGINT`) are texts in the page, so they are saved with
all their digits. A table with an `id` that large gets no page. Texts keep the spaces around them.

Without **only for who is signed in** anybody may read and change the rows.

### Middleware

What runs around every request:

```ocaml
(* timing.ml *)
let () =
  Middleware.use ~name:"timing" (fun next r ->
      let t = Unix.gettimeofday () in
      let a = next r in
      Response.with_header "Server-Timing" (Printf.sprintf "app;dur=%.1f" ((Unix.gettimeofday () -. t) *. 1000.)) a)
```

The first one added is the outermost. Studio lists them by name. A middleware can stop a request as a page does: after
`refuse "..."`, `Auth.need_user ()` or `Page.not_found ()` the visitor gets the same page or text, and the middleware around
it sees that answer.

### Services

`Mesh.register "billing" "http://127.0.0.1:9100" ~prefixes:[ "Billing." ] ()` sends the calls of server functions
whose name starts with `Billing.` to another Lyn app, signed with `LYN_SERVICE_SECRET` (the same in both, 16 characters
or more). `LYN_SERVICE_NAME` names this one. Studio's Overview lists them.

## Tunnels and proxies

A tunnel (ngrok, cloudflared) or a proxy on your computer connects from `127.0.0.1` too, for visitors anywhere. Lyn reads
in its headers for whom: `X-Forwarded-For`, `Forwarded`, `X-Real-IP`, `CF-Connecting-IP`, `True-Client-IP`,
`X-Client-IP`, `X-Cluster-Client-IP`, `Fly-Client-IP` and `X-Forwarded-Host`. Studio and hot reloading answer only when
every address and name in them is this computer's, and not when a proxy sends only `Via` or `X-Forwarded-Proto`, without an
address. Studio says why when it refuses. A visitor through a tunnel gets your pages, and loads them again by hand after a
change. When one fails, they read that something went wrong, and you read in the terminal what it was.

**What Lyn can't see:** anything that passes on no address looks like your own browser, and its visitors get Studio. Don't
let others reach `lyno serve` through one of these:

- a raw TCP forward that ends on your computer: `ssh -R`, `ngrok tcp`;
- a proxy that isn't set to send the address, such as nginx with only `proxy_pass`.

A proxy on your own computer has to send the visitor's address and keep the name that was asked for. In nginx:

```text
proxy_set_header Host $host;
proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
```

In Apache: `ProxyPreserveHost On`; it sends the address by itself. A name other than `localhost` has to be in
[`HOSTS`](configuration.md). When you ask through such a proxy yourself, the address is `127.0.0.1` and Studio is there.
With `TRUSTED_PROXIES=127.0.0.1` it is there only through the proxy: leave that setting to the server your app runs on.

## Components: the component graph

**Components** draws the app as boxes and arrows, in columns from the pages to what they render:

- Every component: pages with their address (`NotFound` is a page without one), layouts, and the other components.
- An arrow from a component to each component it renders, with the props it gives (`title, level, children`). A tag in a
  `{...}`, in a `List.map` or in an attribute's value counts too. `key` is left out: Lyn reads it, the component doesn't
  get it. A layout's dashed arrow points to the pages it is around.
- The props are the labelled parameters, in their order: `~title` is required, `?level` isn't. The type is there when
  it is written, `~(title : string)`, and the default as it is written, `?(level = 1)` gives `1`.
- Contexts as round boxes. An orange arrow comes from each component that changes one (`cart := ...`, `incr n` or
  `decr n`, in a handler or a function of the component), a dotted one goes to each component that only reads it.
  For the cart in [State that components share](context.md), `AddToCart` writes `client:cart` and `CartCount` reads it.
- Click a box for its props, what it renders and with which props, who renders it (and a required prop they leave out),
  the layouts around it and its contexts. Click a context for who writes and who reads it.
- The list on the left filters by name, address or file. Scroll to zoom, drag to move.

`lyno serve` makes the graph each time it builds, from the compiler's own reading of the files: a tag finds its
component as it does when the app is compiled. A component's `id` is its module and name, as in mistakes:
`Ui.Components.Cart.AddToCart`.

`GET /_lyn/studio/api/graph` answers it as JSON, with the same checks as the rest of Studio, and `lyno graph` writes
it out:

```text
{ components: [{ id, name, file, line, kind, route, layouts,
                 props: [{ name, type, required, default }],
                 renders: [{ component, tag, props, line }],
                 contexts: [{ id, key, kind, access, variable }] }],
  contexts:   [{ id, key, kind, default, readers, writers }],
  problems:   [{ file, line, message }] }
```

`kind` is `page`, `layout` or `component`. A context's `kind` is `client` and its `id` is `client:key`: Lyn OCaml has
one kind of context, the state that the components of a page share. A file that can't be read is in `problems`, and the
rest is still drawn. Every Lyn port answers in this shape and draws it with the same view, `lib/ui/studio-graph.js`.
