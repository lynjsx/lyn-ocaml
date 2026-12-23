# Running it for visitors

```bash
lyno check && lyno test && lyno build
```

`dist/` has the program `app` and `public/`. Build on the same kind of computer as the server: a program made on a Mac
doesn't run on Linux. The server needs SQLite's library (`libsqlite3-0` on Ubuntu) and no OCaml.

## On the server

```text
/srv/shop/app          from dist/
/srv/shop/public/      from dist/
/srv/shop/.env         only its user can read it
/srv/shop/database/    from dist/: the migrations; the app makes app.sqlite beside them
/srv/shop/storage/     made by the app: the stored files
```

`lyno build` also takes out of `dist/` what an earlier build copied there and the app no longer has. It names files there that
no build made, and leaves them.

```bash
APP_KEY=...            # lyno key
HOSTS=shop.example
TRUSTED_PROXIES=127.0.0.1
MAIL_COMMAND="sendmail -t -i"
MAIL_FROM=shop@shop.example
```

Start it in that folder. Without `APP_KEY` it doesn't start. With systemd:

```ini
[Service]
User=shop
WorkingDirectory=/srv/shop
ExecStart=/srv/shop/app --port 8000
Restart=always

[Install]
WantedBy=multi-user.target
```

## HTTPS

Lyn speaks HTTP and listens on `127.0.0.1`. Put a server with a certificate in front. With Caddy:

```text
shop.example {
    reverse_proxy 127.0.0.1:8000
}
```

With nginx:

```text
location / {
    proxy_pass http://127.0.0.1:8000;
    proxy_set_header Host $host;
    proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
    proxy_set_header X-Forwarded-Proto $scheme;
}
```

`TRUSTED_PROXIES` lets the app believe what the proxy says: the visitor's address, and that it is HTTPS. Without it every visitor
has the address of the proxy, and [rate limits](server-functions.md) count them all together.

`HOSTS` refuses requests for other names. Leave it empty only if something in front does that.

## A new version

Copy `app.new` beside the old one, rename it to `app`, and restart. New [tables](database.md) are made at the start; a migration that
fails is in the log, and pages that need the database fail until it is mended. Signed-in visitors stay signed in, waiting jobs
stay in the queue.

Run one process: live values, caches and rate limits are in its memory. See [Limits](limits.md).

- `/_lyn/health` answers `ok`.
- The log goes to standard error.
- Back up `database/app.sqlite` and `storage/`: see [Database](database.md#backup).
