# HTTP API

The requests that `nova-cache-server` answers. `cacheApp` in the
`NovaCache.Server` module answers the same requests as a WAI `Application`, so
another server can embed it. Paths are relative to the cache's base URL. The
settings that change the answers, such as `CACHE_API_KEY`, `SIGNING_KEY_FILE`,
`--root-page` and `--allow-open-writes`, are in the README's
[Server](../../README.md#server) section.

`GET /nix-cache-info`, `GET /<hash>.narinfo` and `GET /nar/<file>` are the
requests a Nix client reads a binary cache with. `GET /narinfo-hashes`,
`GET /expired`, removal, reclaim and multipart upload are nova-cache's own.

## Requests

| Method | Path | Authentication | Purpose |
| --- | --- | --- | --- |
| `GET` | `/` | none | A line of plain text, or the `--root-page` file |
| `GET` | `/nix-cache-info` | none | Cache metadata |
| `GET` | `/narinfo-hashes` | write key | The hash of every stored narinfo |
| `GET` | `/<hash>.narinfo` | none | A narinfo |
| `GET` | `/nar/<file>` | none | A NAR |
| `PUT` | `/<hash>.narinfo` | write key | Store a narinfo |
| `PUT` | `/nar/<file>` | write key | Store a NAR |
| `DELETE` | `/<hash>.narinfo` | write key | Remove a narinfo |
| `GET` | `/reclaim` | write key | List what `POST /reclaim` would remove |
| `POST` | `/reclaim` | write key | Remove unreferenced NARs and abandoned uploads |
| `GET` | `/expired` | write key | List the entries nothing has asked for in a while |
| `POST` | `/nar/<file>/uploads` | write key | Begin a multipart upload of a NAR |
| `PUT` | `/nar/<file>/uploads/<id>/<n>` | write key | Upload part `n` of it |
| `POST` | `/nar/<file>/uploads/<id>` | write key | Complete it |

`HEAD` is answered wherever `GET` is. Any other request is answered `404`.

## Conventions

### Names

`<hash>` is the hash of a store path: the 32 nix-base32 characters before the
first `-` of its base name. `<file>` is a NAR's file name. `<id>` is an
upload's id: 32 lowercase hexadecimal digits.

`<hash>` and `<file>` are each one path segment of at most 255 ASCII letters,
digits, `.`, `_`, `+` and `-` that does not start or end with `.` and is not a
Windows reserved device name such as `nul`. The store holds no other name. A
write that names one is refused with `400`, and a read of one is answered `404`.

### Authentication

A request marked write key carries `Authorization: Bearer <key>`, where
`<key>` is the server's `CACHE_API_KEY`. A missing or different value is
answered `401` before the request body is read. The server removes a
byte-order mark and surrounding whitespace from `CACHE_API_KEY` when it starts.

A server started with `--allow-open-writes` and no `CACHE_API_KEY` answers
these requests without the header.

### Responses

A successful `PUT`, `DELETE` or upload completion is answered `200` with the
body `ok`. Every response that this page does not give another type is
`text/plain`, and an error's body is a plain-text message.

### Limits

| What | Limit | Over the limit |
| --- | --- | --- |
| A narinfo's body | 4 MiB (4,194,304 bytes) | `413` |
| A NAR's body, and the parts of one upload together | 4 GiB (4,294,967,296 bytes) | `413` |
| The body that completes an upload | 1 KiB (1,024 bytes) | `413` |
| The parts of one upload | 10,000 | `400` |

A declared `Content-Length` over a limit is refused before any of the body is
read. A body that crosses a limit while it streams is refused, and nothing of
it is kept.

### Ordering

A narinfo upload holds the store against removal from the check of its NAR
through its write, and the rename of a NAR into `nar/` holds it for the
rename. `DELETE /<hash>.narinfo` and `POST /reclaim` hold it alone: each waits
for those holds to end, and a narinfo upload or a rename into `nar/` waits for
it. So a narinfo is never stored naming a NAR that a reclaim removes. A reclaim
reads every narinfo while it holds the store, so on a store with many entries
it holds uploads up for as long as that read takes. `GET /reclaim` and
`GET /expired` hold the store as a narinfo upload does while they read, so a
removal waits for them. One server serves a store directory.

## Reading

### `GET /`

`200` with `nova-cache: a Nix binary cache` and a line feed. With
`--root-page FILE`, `200` with the file as `text/html; charset=utf-8`; the
server reads the file once, when it starts, and does not start if it cannot.

### `GET /nix-cache-info`

`200` with:

```text
StoreDir: /nix/store
WantMassQuery: 1
Priority: 50
```

### `GET /narinfo-hashes`

| Status | Meaning |
| --- | --- |
| `200` | One hash per line, in no stated order. The body is empty when no narinfo is stored. `Cache-Control: no-store` |
| `401` | The write key is missing or wrong |

### `GET /<hash>.narinfo`

| Status | Meaning |
| --- | --- |
| `200` | The narinfo, as `text/x-nix-narinfo`. `Cache-Control: public, max-age=3600, must-revalidate` |
| `404` | No such entry |
| `500` | The narinfo could not be read |

### `GET /nar/<file>`

| Status | Meaning |
| --- | --- |
| `200` | The NAR, streamed from disk, as `application/octet-stream`. `Cache-Control: public, max-age=31536000, immutable` |
| `404` | No such NAR |

## Writing

### `PUT /<hash>.narinfo`

The body is a narinfo of at most 4 MiB. The server stores it only if:

- it is UTF-8 and parses as a narinfo;
- `StorePath` is `/nix/store/<hash>-<name>`, is not a derivation, and carries
  the `<hash>` the request names;
- `NarHash` and `FileHash` parse as hashes, `NarSize` is above zero and
  `FileSize` is not negative;
- each of `References` is a base name `<hash>-<name>`, and `Deriver`, if
  present, is one too or is `unknown-deriver`;
- `URL` is `nar/<file>`, and `FileSize` and `FileHash` are present;
- `nar/<file>` is stored, is `FileSize` bytes long and hashes to `FileHash`.

The server stores the narinfo it renders from the fields it parsed, not the
bytes it received. A field it does not know is dropped, a key that repeats
keeps its last value (every `Sig` line is kept), the fields come out in a fixed
order, and a missing `Compression` is stored as `bzip2`. When
`SIGNING_KEY_FILE` is set, the server appends its signature after the
narinfo's own `Sig` lines. A narinfo for a hash the cache holds replaces that
entry, and the NAR the old entry named stays until a reclaim.

| Status | Meaning |
| --- | --- |
| `200` | Stored |
| `400` | A condition above does not hold, or `<hash>` is not a name the store holds |
| `401` | The write key is missing or wrong |
| `413` | The body is over 4 MiB |
| `500` | The stored NAR could not be read, or the signature could not be made |

### `PUT /nar/<file>`

The body is the NAR's bytes. The server streams it to a temporary file and
renames the file into `nar/` once it is whole, replacing a NAR of that name.

| Status | Meaning |
| --- | --- |
| `200` | Stored |
| `400` | `<file>` is not a name the store holds |
| `401` | The write key is missing or wrong |
| `413` | The body is over 4 GiB |

### `DELETE /<hash>.narinfo`

Removes the entry. Its NAR stays under `nar/`, and `GET /nar/<file>` still
serves it, until a reclaim removes it.

| Status | Meaning |
| --- | --- |
| `200` | Removed |
| `400` | `<hash>` is not a name the store holds |
| `401` | The write key is missing or wrong |
| `404` | No such entry |
| `500` | The file could not be removed |

## Reclaim

`GET /reclaim` lists what `POST /reclaim` removes, and removes nothing. Both
take one optional query parameter, `min-age-hours`: a whole number of hours,
in decimal with no sign and no leading zero, `336` (two weeks) by default.
Any other query is refused with `400`. A reclaim removes:

- Each file under `nar/` that no narinfo's `URL` names and that was last
  modified at least the minimum age ago. A NAR stored again restarts its age.
- Each multipart upload with no activity for at least the minimum age.

| Status | Meaning |
| --- | --- |
| `200` | The report |
| `400` | The query is not one `min-age-hours` as above |
| `401` | The write key is missing or wrong |
| `409` | Nothing was removed, because a narinfo cannot be read or parsed or its `URL` is not `nar/<file>`, or because the store holds NARs and no narinfo |
| `500` | `POST` removed what it could and a removal failed, or the store could not be scanned |

The `409` body has a line for each narinfo that blocks the reclaim, or says
that the store holds NARs and no narinfo.

### The report

The report is `text/plain` with `Cache-Control: no-store`, a line to each
item. `GET` writes:

```text
minimum age: <n> hours
unreferenced: nar/<file> (<n> bytes)
abandoned: nar/<file>/uploads/<id> (<n> bytes)
eligible: <n> NARs, <n> bytes; <n> abandoned uploads, <n> bytes
kept, younger than the minimum age: <n> NARs, <n> uploads
```

A count of one is written in the singular, such as `1 NAR` or `1 byte`.
`unreferenced` and `abandoned` lines come once for each NAR and upload found.
`POST` writes the same, with `removed:` in place of `unreferenced:` and
`abandoned:`, a `failed: <path>: <reason>` line for each removal that failed,
and `reclaimed:` in place of `eligible:`, counting what was removed.

A NAR uploaded during a reclaim is kept. A narinfo that arrives for a NAR the
reclaim removed is refused with `400`, as one for a NAR never uploaded is.

## Expired entries

`GET /expired` lists the entries that have expired, and removes nothing. An
entry is used when its narinfo is stored or served. It has expired when it
was last used longer ago than the retention and an hour, and no entry used
since refers to it, directly or through others. The request takes one optional
query parameter, `retention-hours`: a whole number of hours, in decimal with
no sign and no leading zero, at least `744` (31 days), and `2160` (90 days) by
default. Any other query is refused with `400`.

An entry can expire while machines still have its path:

- A machine that has a path does not ask for it. A release that nobody fetches
  again expires, unless an entry in use refers to it. No entry can be marked as
  one to keep.
- A push that finds an entry stored and skips it, without requesting its
  narinfo, does not use it.
- A Nix client goes on using a narinfo it was served, for 30 days by default,
  and a proxy can answer for the server for hours. The least retention covers
  both.
- A request for the NAR alone is not a use, so a client whose
  `narinfo-cache-positive-ttl` is longer than the default, or a mirror that
  keeps narinfos, is not seen.
- What a path missing from the store refers to is unknown, so an entry that
  only such a path needs expires.

The list is a snapshot. An entry on it can be requested, or referred to by a
new entry, as soon as it is made.

The store records a use as the modification time of the narinfo's file, to
within an hour. The server notes that it does so every ten minutes, in the
file `servings` at the store's root. The record begins when the server first
runs on the store. It begins again when a use cannot be recorded, when the
clock goes back, and after more than an hour without a note, as when the server
is stopped or the disk is full for that long, or an older backup is put back.
It does not show what another server serves without noting it, such as an older
version on the same store or a server with a copy of the store.

The store's files must belong to the server's user, since on Linux and macOS
only a file's owner can set its time. After putting a narinfo file in the store
by hand, remove `servings`. A server that embeds `cacheApp` keeps the record by
running in `withServingsNoted`, from `NovaCache.Store`.

| Status | Meaning |
| --- | --- |
| `200` | The report |
| `400` | The query is not one `retention-hours` as above |
| `401` | The write key is missing or wrong |
| `409` | A narinfo cannot be read or parsed, its `URL` is not `nar/<file>` or one of its `References` is not a base name; or the store has no unbroken record of uses, or one shorter than the retention; or no entry was used within the retention |
| `500` | The store could not be scanned |

The `409` body has a line for each narinfo at fault, or says which of the
other causes it is.

The report is `text/plain` with `Cache-Control: no-store`:

```text
server time: <time>
recorded since: <time>
retention: <n> hours
expired: <store path> (last used <time>)
expired: <n> paths; <n> NARs, <n> bytes
kept: <n> paths used within the retention, <n> paths those refer to
```

An `expired` line comes once for each entry, the longest unused first. Times
are in UTC. The NARs counted are those that only expired entries name. A count
of one is written in the singular.

## Multipart upload

A proxy in front of the server can refuse a request body over its own limit.
A NAR over that limit goes up in parts, one request each. The three requests
need the write key. Their error statuses are:

| Status | Meaning |
| --- | --- |
| `400` | `<file>`, the part number or the completion body is not valid |
| `401` | The write key is missing or wrong |
| `404` | No such upload of that file: never begun, completed, or reclaimed |
| `409` | The part would leave a gap, or the upload holds other parts or another size than the completion declares |
| `413` | The parts would hold more than 4 GiB, the completion declares a `FileSize` over 4 GiB, or its body is over 1 KiB |

### `POST /nar/<file>/uploads`

Begins an upload of `nar/<file>`. `201` with `Location: uploads/<id>` and the
upload's `<id>` followed by a line feed as the body. `400` when `<file>` is not
a name the store holds, or is longer than 222 characters, the most an upload
can stage. Nothing of an upload is under `nar/` before it completes.

### `PUT /nar/<file>/uploads/<id>/<n>`

Uploads part `n`: a whole number from 1 to 10,000, in decimal with no sign and
no leading zero. Part `n` is accepted once the upload holds parts 1 to `n - 1`.
A part sent again replaces the part held. The server streams the part to disk
and holds it whole or not at all. `200` when the part is held.

### `POST /nar/<file>/uploads/<id>`

Completes the upload. The body is two lines, in either order, each once, with
each value in decimal with no sign and no leading zero:

```text
Parts: 3
FileSize: 107200936
```

`Parts` is the number of parts sent and `FileSize` the bytes they hold
together. The server joins the parts into `nar/<file>` only when it holds
exactly that many parts and they join to exactly that size. Any other line in
the body is refused with `400`. `200` when the NAR is in place. After a `409`
the parts are kept.

### Retrying

A part whose response is lost can be sent again. A `404` or `409` for a part
sent in order means the server no longer holds the parts before it, such as
after a reclaim removed the upload.

The server joins the whole NAR before it answers, so a completion's response
can be lost, and a retry can meet the first attempt still joining. Whether the
NAR is stored is decided by the narinfo upload, which checks the NAR's
`FileSize` and `FileHash`.
