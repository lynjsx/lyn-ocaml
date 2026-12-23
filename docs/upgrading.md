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

## 0.2.2

A security fix for apps that visitors can reach. Build and deploy yours again; there is nothing to change in it.

- One upload with a very long file name could keep a program busy for minutes. Such a name takes no time now.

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
