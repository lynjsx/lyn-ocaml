# Studio

http://127.0.0.1:8000/_lyn/studio, while `lyno serve` runs:

| | |
|---|---|
| Addresses | pages and endpoints, and who may open them |
| Components | the component graph: props, what renders what, layouts, and who reads or writes each context |
| Server functions | what the browser can call, and who may |
| Schedules | with a button that runs one now |
| Tables | the first 100 rows of each |
| Jobs | status and error; failed ones can be tried again |
| Mail | what would have gone out |

It has no password. That is why it is only there in development, and only for a browser on the same computer. The built
program has no Studio.

Look at **Addresses** and **Server functions** before you put an app online: `public` stands beside everything that
anybody may use.

## Tunnels and proxies

A tunnel (ngrok, cloudflared) or a proxy on your computer connects from `127.0.0.1` too, for visitors anywhere. Lyn reads
in its headers for whom: `X-Forwarded-For`, `Forwarded`, `X-Real-IP`, `CF-Connecting-IP`, `True-Client-IP`,
`X-Client-IP`, `X-Cluster-Client-IP`, `Fly-Client-IP` and `X-Forwarded-Host`. Studio and hot reloading answer only when
every address and name in them is this computer's, and Studio says why when it refuses. A visitor through a tunnel gets
your pages, and loads them again by hand after a change.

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
rest is still drawn. Every Lyn port answers in this shape and draws it with the same view, `lib/studio-graph.js`.
