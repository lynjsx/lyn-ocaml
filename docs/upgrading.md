# New versions

```bash
cd lyn-ocaml
git pull
make install PREFIX=$HOME/.local
```

Then, in your app:

```bash
lyno version
lyno check && lyno test
```

`lyno` compiles your app anew when Lyn or OCaml changed. Build and deploy it again: the program in `dist/` has its own copy of Lyn.

Before 1.0 a version may change how something is written. This page will say what and how.

## Next

Nothing has to change. Studio and the Admin Console are the pages every Lyn port shares, with all their tabs. Studio's
Schedules and Mail are in [**Activity**](studio.md#activity-what-the-app-does-when-nobody-looks), so in development the last 50
mails and each task's last run are kept for a day in `.lyn-cache/studio`. The Admin Console
asks who is there when the app has accounts, and answers 403, not 404, to somebody who may use none of its panels.

Studio, the Admin Console without a password and its quick sign-in look harder at who is on [this
computer](security.md#this-computer): a tunnel or proxy that names the visitor in any of eight headers, or another host in
`X-Forwarded-Host`, is refused; a proxy that names only 127.0.0.1 isn't, and `Via` alone no longer counts. In development,
an app whose only sign-in is its users table opens the console only on this computer; set `LYN_ADMIN_PASSWORD` to sign in
from elsewhere. Quick sign-in sessions from before end once.

The Admin Console checks the host name as lyn-php does: in development also with `LYN_ADMIN_PASSWORD`, and on a server
whose only sign-in is the users table. A console you open under a name of your own (`shop.example`, a tunnel's name) needs
`LYN_ADMIN_HOSTS=shop.example` in `.env`; the 403 says so. Studio's and the console's calls answer `400` to a body
that isn't a JSON object and `422` to a field of the wrong type; a queue job, an account or a user that isn't there is
`404`; times in the queue and the profiler are Unix seconds (numbers), and whole numbers past 2^53 in the Database tab are
texts.

Studio's UI Kit is new, and with it the live demos of components from GitHub. Each is built and rendered in a folder of its
own that is removed afterwards, by processes with time, output and memory limits, without your app's environment, your
files and a network. A demo that uses more than a component needs isn't built: see [A component's live
demo](studio.md#a-components-live-demo).

**Text typed before the page has started.** What a visitor typed or chose in an `<input>` (also a checkbox or a radio
button) or a `<textarea>` before the page's JavaScript ran, or what the browser filled in after a reload, now stays in
markup that the browser makes again, when the server wrote the field for the value the state has. The state doesn't know it
until an event reports it, and that markup shows the state again when it changes before then. A `<select>` shows the state
from the start. `<textarea value={...}>` keeps its text when the page has loaded, also one that starts with a line break,
and `<select value={...}>` marks one option.

**Two states in one `let ... and ...`** crashed `lyno`; now it is a mistake with its line. Give each a `let` of its own.

**A database that can't be opened when the app starts** no longer stops an app with jobs: the queue tries again every two
seconds.

**Temporary files of `lyno`.** Stopped in the middle of a build, `lyno` left two small files (`lyno......out` and `.err`) in
the system's temporary folder. It leaves none now; delete the old ones when you like.

lyn.json and the folders are the same in every port now (see [Project structure](project-structure.md)). An app
made before keeps working and says once what is new:

```text
lyno: lyn.json: "title" is now "name"
lyno: data/app.db: the database is now database/app.sqlite (or name it in lyn.json's "database")
```

To take the new layout: rename `"title"` to `"name"` in lyn.json, move `data/app.db` to `database/app.sqlite` and
`data/files` to `storage/`.

## 0.2.1

A security fix for `lyno serve`; built programs aren't affected. In your app there is nothing to change.

- Studio answers only a browser on your computer. Before, visitors of a tunnel or proxy that names them only in
  `CF-Connecting-IP`, `True-Client-IP`, `X-Client-IP`, `X-Cluster-Client-IP` or `Fly-Client-IP` got it too.
- Hot reloading is only for your computer too. On a phone or through a tunnel, load the page again after a change.
- A proxy on your computer that sends only addresses of this computer gets Studio now.
- [What Lyn can't see](studio.md#tunnels-and-proxies): `ssh -R`, `ngrok tcp`, and proxies that don't send the address.

## 0.2.0

Nothing to change. Studio has a Components page: the component graph of your app, made by `lyno serve`
(a program not started by `lyno serve` has no graph). `lyno graph` writes the same as JSON.

## 0.1.1

Nothing to change. `live()` loses no event when a page is open in several tabs.

## 0.1.0

The first one.
