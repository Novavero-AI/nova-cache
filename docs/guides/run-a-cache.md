# Run a binary cache

nova-cache-server serves a directory as a Nix binary cache over HTTP. This
guide starts one, gives it a signing key, pushes store paths to it from
nova-nix, substitutes from it, and removes entries to reclaim space. Every
request the server answers is in [the HTTP API](../reference/http-api.md).

## What you need

- nova-nix, installed as
  [install-nova-nix](https://github.com/Novavero-AI/install-nova-nix#readme)
  describes.
- A clone of nova-cache, with GHC 9.14.1 and cabal to build the server from
  it. The server is an executable behind the `server` flag.
- A host that the machines that push to the cache and substitute from it can
  reach. The server speaks HTTP only, and every write sends the write key, so
  put a reverse proxy that terminates TLS in front of it for any network you
  do not control.

## Make the keys

The cache holds two secrets. The write key authenticates every push and
removal. The signing key signs each narinfo the server stores, so that
machines that substitute can check what they download.

The write key is a long random string. The signing key is one
`key generate-secret` writes, named after the cache's host and a number:

```console
$ openssl rand -hex 32 > cache-api-key
$ nova-nix key generate-secret --key-name cache.example.org-1 > cache-secret-key
$ nova-nix key convert-secret-to-public < cache-secret-key
```

The last command prints the public key: the key's name, a colon and the base64
of 32 bytes. Machines that substitute from the cache trust it. Keep
`cache-api-key` and `cache-secret-key` private, and out of any repository.

## Start the server

Build and run it from the clone. `CACHE_API_KEY` is the write key,
`SIGNING_KEY_FILE` names the signing key's file, and `--store` is the
directory the cache keeps its entries in:

```sh
keys=$PWD
git clone https://github.com/Novavero-AI/nova-cache
cd nova-cache
CACHE_API_KEY="$(cat "$keys/cache-api-key")" SIGNING_KEY_FILE="$keys/cache-secret-key" \
  cabal run --flag server nova-cache-server -- --port 5000 --store "$keys/nix-cache"
```

The server prints its settings as it starts, among them `signing: enabled`,
`write auth: enabled` and `public key:`, which matches what
`key convert-secret-to-public` printed. It refuses to start without
`CACHE_API_KEY`. Run one server for a store directory.

From another terminal, check that it answers:

```sh
curl -fsS http://127.0.0.1:5000/nix-cache-info
```

```text
StoreDir: /nix/store
WantMassQuery: 1
Priority: 50
```

To keep it running as a service, [`deploy/nova-cache.service`](../../deploy/nova-cache.service)
is a systemd unit that runs the server as its own user, binds it to
`127.0.0.1` for a reverse proxy on the same host, and hands it the signing key
as a credential. Stopping the unit lets the server finish the requests it is
serving, for up to 30 seconds. [`deploy/Caddyfile`](../../deploy/Caddyfile) is
the public cache's own Caddy configuration: it serves `http://cache.novavero.ai`
as plain HTTP behind a Cloudflare tunnel, and holds a request for up to 45
seconds while the server restarts, sending it once the server is back. For
your own cache, change the site address, and the scheme and `default_bind` if
Caddy terminates TLS or listens elsewhere; keep the `reverse_proxy` address the
same as the server's `--host` and `--port`. The settings the server reads are
in [Configuration](../../README.md#configuration).

## Push to it and substitute from it

nova-nix pushes to the server with `nova-nix push --cache URL --key-file
cache-api-key PATH`, and a machine substitutes from it once it lists the
cache's URL and trusts the public key `key convert-secret-to-public` printed.
[Use binary caches](https://github.com/Novavero-AI/nova-nix/blob/main/docs/guides/binary-caches.md)
shows both. A push reads back the first narinfo it pushed to check that the
server signed it, so start the server with `SIGNING_KEY_FILE`. A NAR over
64 MiB goes up in parts, so a proxy that limits the size of a request body does
not refuse it.

## Remove entries and reclaim space

nova-nix has no command for removal. The server does it through requests that
carry the write key. Set the key and the cache's URL once:

```sh
auth="Authorization: Bearer $(cat cache-api-key)"
cache=https://cache.example.org
```

List the hash of every entry, one to a line:

```sh
curl --fail-with-body -sS -H "$auth" "$cache/narinfo-hashes"
```

List the entries that nobody has asked for in 90 days and that no entry asked
for since needs, with the space they take. The answer is `409` until the server
has recorded what it serves for that long. `?retention-hours=1440` asks for 60
days in place of 90, and 31 days is the least. This removes nothing, and
[a listed entry can still be wanted](../reference/http-api.md#expired-entries):

```sh
curl --fail-with-body -sS -H "$auth" "$cache/expired"
```

Remove an entry. `HASH` stands for its hash. The path stops being
substitutable at once, but its NAR stays under `nar/`, and is still served,
until a reclaim removes it:

```sh
curl --fail-with-body -sS -X DELETE -H "$auth" "$cache/HASH.narinfo"
```

List the NARs that no entry names and the uploads that were abandoned. This
removes nothing:

```sh
curl --fail-with-body -sS -H "$auth" "$cache/reclaim"
```

Remove them. The answer is a report of what was removed:

```sh
curl --fail-with-body -sS -X POST -H "$auth" "$cache/reclaim"
```

A reclaim takes only what is at least `min-age-hours` old, 336 hours (two
weeks) by default, and the request can set it, as in
`POST /reclaim?min-age-hours=24`. Set it longer than your longest push, since a
NAR is unreferenced until its push sends the narinfo.

A reclaim that answers `409` removed nothing, and its body says why. Replace or
delete each narinfo it names and run it again. If you remove every entry, a
reclaim answers `409`; to remove the NARs then, stop the server and delete
them. [Reclaim](../reference/http-api.md#reclaim) gives every cause of a `409`.

A reclaim can run while pushes are in progress, and uploads wait while one
runs. A narinfo that arrives for a NAR a reclaim removed is refused, and the
push's next attempt uploads the NAR again. A machine that holds the narinfo of
a removed NAR treats it as a missing substitute and tries its next
substituter.

## Where to go next

- [The HTTP API](../reference/http-api.md): every request the server answers,
  and the reports on expired entries and on a reclaim.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): `push`,
  the `key` commands and the substituter settings.
