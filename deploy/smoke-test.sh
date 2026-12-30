#!/usr/bin/env bash
# Start nova-cache.service on this machine as the deploy installs it, and
# check what the unit's sandbox could break: that the server starts, notes its
# record of servings in the store, reads its signing key and the root page the
# unit names, accepts an authenticated write and refuses another, that a store
# another user owned becomes the service's, and that the server answers on
# loopback alone.  It then stops the unit during a download, which must
# finish, and checks that an upload cut off part way was not stored.  Behind a
# Caddy running deploy/Caddyfile, it checks that a GET and a PUT made while
# the unit is stopped are held and answered once it starts, that a download in
# progress when Caddy reloads finishes, and that restarting the unit under a
# download, as the deploy does, refuses the unit's port at once, answers a GET
# and a PUT made meanwhile, and ends the stop without systemd killing the
# server.
#
# The keys are made here and stand in for the host's.  The machine is a
# throwaway: the script installs into /usr/local/bin, /etc and /var/lib and
# removes nothing.
#
# Usage: smoke-test.sh SERVER
#   SERVER   the nova-cache-server binary to install
# The caddy binary must be on the PATH, and port 80 free for it.
set -euo pipefail

server=${1:?the nova-cache-server binary}
here=$(cd "$(dirname "$0")" && pwd)
command -v caddy > /dev/null || { echo "caddy is not on the PATH" >&2; exit 2; }

readonly PORT=5000
readonly STORE=/var/lib/nix-cache
readonly SIGNING_KEY_NAME=smoke-test-1
readonly WRITE_KEY=smoke-test-write-key
# A NAR's file name is its hash in base 32; the server stores any name of
# that shape.
readonly NAR=0000000000000000000000000000000000000000000000000000.nar
readonly BODY='smoke test'
# NARs the requests made while the server is stopped or restarting write.
readonly STOPPED_PUT_NAR=3${NAR#0}
readonly RESTART_PUT_NAR=4${NAR#0}
# The NARs of two uploads of no declared length, one whole and one cut off.
readonly CHUNKED_NAR=5${NAR#0}
readonly CUT_NAR=6${NAR#0}
# A NAR far larger than the sockets' buffers, so that a download held to
# DOWNLOAD_RATE is still being sent when the server is stopped.
readonly LARGE_NAR=2${NAR#0}
readonly LARGE_MIB=64
readonly DOWNLOAD_RATE=16M
# Seconds to wait for a download to begin, for the server to answer or for
# its record of servings, and the pause between looks.
readonly WAIT_SECONDS=10
readonly POLL_SECONDS=0.1
# Seconds a stop has to refuse the server's port: a stop closes it at once,
# long before the download it waits for ends.
readonly CLOSE_SECONDS=2
# How long a request waits at Caddy with the server stopped before the server
# starts: long enough to tell a request Caddy holds from one it refuses.
readonly HOLD_SECONDS=3

base=http://127.0.0.1:$PORT
caddy_started=

pass() { echo "ok    $*"; }
fail() {
  echo "FAIL  $*" >&2
  sudo journalctl -u nova-cache.service --no-pager -n 40 >&2 || true
  exit 1
}

# Succeed when the server answers on loopback, waiting for it to start.
wait_for_server() {
  curl --fail --silent --show-error --output /dev/null \
    --retry 10 --retry-connrefused --retry-delay 1 "$base/nix-cache-info"
}

# Run a command until it succeeds, for at most the given number of seconds.
wait_until() {
  local deadline=$((SECONDS + $1))
  shift
  until "$@"; do
    [ "$SECONDS" -lt "$deadline" ] || return 1
    sleep "$POLL_SECONDS"
  done
}

# Start a download of the large NAR from a URL in the background, held to
# DOWNLOAD_RATE, with any further curl arguments, and wait until it is under
# way, so that what the caller does next lands in the middle of it.
start_download() {
  local url=$1
  shift
  curl --fail --silent --show-error --limit-rate "$DOWNLOAD_RATE" \
    "$@" --output "$work/download" "$url" &
  download=$!
  wait_until "$WAIT_SECONDS" test -s "$work/download" || fail "the download did not begin"
  kill -0 "$download" 2> /dev/null || fail "the download ended before it was interrupted"
}

# Succeed when the download start_download began ran to its end and holds
# what was uploaded.
finish_download() {
  wait "$download" || fail "$1"
  cmp -s "$work/large" "$work/download" || fail "$1: the file differs from the upload"
  rm -f "$work/download"
}

# Succeed when the server's port refuses a connection.  A connection that is
# accepted and not answered ends in curl's timeout instead, status 28.
port_closed() {
  local status=0
  curl --silent --output /dev/null --max-time 2 "$base/" || status=$?
  [ "$status" = 7 ]
}

# Upload a NAR with no declared length, given its body in chunked framing as
# printf's %b reads it, and close the connection without reading the answer.
put_chunked() {
  exec 3<> "/dev/tcp/127.0.0.1/$PORT"
  printf 'PUT /nar/%s HTTP/1.1\r\nHost: 127.0.0.1\r\nAuthorization: Bearer %s\r\nTransfer-Encoding: chunked\r\n\r\n%b' \
    "$1" "$WRITE_KEY" "$2" >&3
  exec 3>&-
}

service_active() {
  [ "$(systemctl is-active nova-cache.service)" = active ]
}

# Start a GET of nix-cache-info through Caddy in the background, with its
# status in a file; start_put does the same for a PUT of BODY to a NAR.
start_get() {
  curl "${via_caddy[@]}" --silent --output "$1.body" --write-out '%{http_code}' \
    "http://$site/nix-cache-info" > "$1" &
}
start_put() {
  curl "${via_caddy[@]}" --silent --output /dev/null --write-out '%{http_code}' \
    -X PUT -H "Authorization: Bearer $WRITE_KEY" --data-binary @"$work/body" \
    "http://$site/nar/$1" > "$2" &
}

# Succeed when a background request, given its description, process and
# status file, ended with 200.
answered_200() {
  wait "$2" || fail "$1 failed"
  [ "$(cat "$3")" = 200 ] || fail "$1 answered $(cat "$3")"
}

# A store another user owns, as the host's is before this unit's first
# deploy there.
sudo mkdir -p "$STORE/nar"
echo kept | sudo tee "$STORE/nar/pre-existing" > /dev/null
sudo chown -R "$(id -un)" "$STORE"

work=$(mktemp -d)
cleanup() {
  rm -rf "$work"
  if [ -n "$caddy_started" ]; then
    sudo caddy stop > /dev/null 2>&1 || true
  fi
}
trap cleanup EXIT

# An Ed25519 key as Nix writes one: the name, then the seed and the public
# key in base 64.  Each is the last 32 bytes of its DER encoding.
openssl genpkey -algorithm ed25519 -out "$work/key.pem"
{
  printf '%s:' "$SIGNING_KEY_NAME"
  {
    openssl pkey -in "$work/key.pem" -outform DER | tail -c 32
    openssl pkey -in "$work/key.pem" -pubout -outform DER | tail -c 32
  } | base64 -w 0
  echo
} > "$work/secret-key"
sudo install -D -m 0600 -o root -g root "$work/secret-key" /etc/nix-cache/secret-key
printf 'CACHE_API_KEY=%s\n' "$WRITE_KEY" |
  sudo sh -c 'umask 077; cat > /etc/nix-cache/env'

sudo install -m 0755 "$server" /usr/local/bin/nova-cache-server
sudo install -D -m 0644 "$here/index.html" /usr/local/share/nova-cache/index.html
sudo install -D -m 0644 "$here/nova-cache.sysusers" /etc/sysusers.d/nova-cache.conf
sudo systemd-sysusers /etc/sysusers.d/nova-cache.conf
sudo install -m 0644 "$here/nova-cache.service" /etc/systemd/system/nova-cache.service
sudo systemctl daemon-reload
sudo systemctl start nova-cache.service

wait_for_server || fail "the server does not answer on loopback"
[ "$(systemctl is-active nova-cache.service)" = active ] || fail "the service is not active"
pass "the server runs under the unit and answers on loopback"

# Only the service's user and root can read the file.
wait_until "$WAIT_SECONDS" sudo grep -q -s '^Noted: ' "$STORE/servings" ||
  fail "the server noted no record of servings in $STORE/servings"
pass "the server notes its record of servings"

# The server logs the public key of the signing key it loaded.
sudo journalctl -u nova-cache.service --no-pager | grep -q -F "public key: $SIGNING_KEY_NAME:" ||
  fail "the server logged no public key named $SIGNING_KEY_NAME, so it did not read its signing key"
pass "the server read its signing key"

page=$(sed -n 's/^ExecStart=.* --root-page \([^ ]*\).*$/\1/p' "$here/nova-cache.service")
[ -n "$page" ] || fail "the unit's ExecStart names no --root-page"
curl --fail --silent --show-error "$base/" | cmp -s - "$page" ||
  fail "the root does not serve $page"
pass "the root serves the page the unit names"

code=$(printf '%s' "$BODY" | curl --silent --output /dev/null --write-out '%{http_code}' \
  -X PUT -H "Authorization: Bearer $WRITE_KEY" --data-binary @- "$base/nar/$NAR")
[ "$code" = 200 ] || fail "an authenticated write answered $code"
[ "$(curl --fail --silent --show-error "$base/nar/$NAR")" = "$BODY" ] ||
  fail "the written NAR does not read back"
pass "an authenticated write is stored and read back"

code=$(printf '%s' "$BODY" | curl --silent --output /dev/null --write-out '%{http_code}' \
  -X PUT -H "Authorization: Bearer wrong" --data-binary @- "$base/nar/1${NAR#0}")
[ "$code" = 401 ] || fail "a write with the wrong key answered $code"
pass "a write with the wrong key is refused"

for path in "$STORE" "$STORE/nar/pre-existing" "$STORE/nar/$NAR"; do
  owner=$(sudo stat -c %U "$path")
  [ "$owner" = nova-cache ] || fail "$path belongs to $owner"
done
pass "the store another user owned is the service's"

address=$(hostname -I | awk '{ print $1 }')
if curl --silent --max-time 3 --output /dev/null "http://$address:$PORT/nix-cache-info"; then
  fail "the server answers on $address"
fi
pass "the server does not answer on $address"

# Two uploads whose client goes away once it has sent them, the second inside
# a chunk that says it holds 255 bytes (ff).  The server accepts both before
# the upload below, so it has ended both when the stop after that returns.
put_chunked "$CHUNKED_NAR" "$(printf '%x' "${#BODY}")\r\n$BODY\r\n0\r\n\r\n"
put_chunked "$CUT_NAR" "ff\r\n$BODY"

# The server finishes the requests it is serving when it is stopped.
head -c $((LARGE_MIB * 1024 * 1024)) /dev/urandom > "$work/large"
code=$(curl --silent --output /dev/null --write-out '%{http_code}' \
  -X PUT -H "Authorization: Bearer $WRITE_KEY" -H 'Expect:' \
  --data-binary @"$work/large" "$base/nar/$LARGE_NAR")
[ "$code" = 200 ] || fail "uploading $LARGE_MIB MiB answered $code"
start_download "$base/nar/$LARGE_NAR"
sudo systemctl stop nova-cache.service
finish_download "a download in progress when the server was stopped did not finish"
sudo systemctl start nova-cache.service
wait_for_server || fail "the server does not answer after it was started again"
pass "a download in progress when the server is stopped finishes"

[ "$(curl --fail --silent --show-error "$base/nar/$CHUNKED_NAR")" = "$BODY" ] ||
  fail "a whole upload of no declared length does not read back"
code=$(curl --silent --output /dev/null --write-out '%{http_code}' "$base/nar/$CUT_NAR")
[ "$code" = 404 ] || fail "an upload that was cut off reads back with $code"
pass "an upload that is cut off is not stored"

# Behind Caddy, a request made while the server is stopped waits for it,
# whatever its method.
caddy validate --config "$here/Caddyfile" --adapter caddyfile ||
  fail "Caddy does not accept deploy/Caddyfile"
site=$(sed -n 's|^http://\([^ ]*\) {$|\1|p' "$here/Caddyfile")
[ -n "$site" ] || fail "deploy/Caddyfile has no http:// site"
sudo caddy start --config "$here/Caddyfile" --adapter caddyfile ||
  fail "Caddy does not start under deploy/Caddyfile"
caddy_started=1
# Caddy listens on port 80 for the site's name, which this machine does not
# resolve to it.
via_caddy=(--resolve "$site:80:127.0.0.1")
printf '%s' "$BODY" > "$work/body"

sudo systemctl stop nova-cache.service
start_get "$work/stopped-get"
stopped_get=$!
start_put "$STOPPED_PUT_NAR" "$work/stopped-put"
stopped_put=$!
sleep "$HOLD_SECONDS"
for held in "$stopped_get" "$stopped_put"; do
  kill -0 "$held" 2> /dev/null ||
    fail "Caddy answered a request made while the server was stopped, instead of holding it"
done
sudo systemctl start nova-cache.service
answered_200 "the GET Caddy held while the server was stopped" "$stopped_get" "$work/stopped-get"
answered_200 "the PUT Caddy held while the server was stopped" "$stopped_put" "$work/stopped-put"
grep -q -F 'StoreDir:' "$work/stopped-get.body" || fail "the GET Caddy held was not answered by the server"
[ "$(curl --fail --silent --show-error "$base/nar/$STOPPED_PUT_NAR")" = "$BODY" ] ||
  fail "the PUT Caddy held did not reach the store"
pass "a GET and a PUT made while the server is stopped are held and answered once it starts"

# A reload of Caddy leaves the connections it holds alone.
start_download "http://$site/nar/$LARGE_NAR" "${via_caddy[@]}"
sudo caddy reload --config "$here/Caddyfile" --adapter caddyfile --force ||
  fail "Caddy does not reload deploy/Caddyfile"
finish_download "a download in progress when Caddy reloaded did not finish"
pass "a download in progress when Caddy reloads finishes"

# The deploy's own sequence: the server restarts while a download through
# Caddy is in progress.  The port closes at once, so a request made now waits
# at Caddy; the stop ends when the download does, however many idle
# connections Caddy holds; and systemd does not have to kill the server.
since=$(date '+%Y-%m-%d %H:%M:%S')
start_download "http://$site/nar/$LARGE_NAR" "${via_caddy[@]}"
sudo systemctl restart nova-cache.service &
restart=$!
wait_until "$CLOSE_SECONDS" port_closed ||
  fail "the server's port was not refused $CLOSE_SECONDS seconds into a stop"
[ "$(systemctl is-active nova-cache.service)" = deactivating ] ||
  fail "the server was not stopping while its port was refused"
start_get "$work/restart-get"
restart_get=$!
start_put "$RESTART_PUT_NAR" "$work/restart-put"
restart_put=$!
finish_download "a download in progress when the server restarted did not finish"
wait_until "$WAIT_SECONDS" service_active ||
  fail "the server was not back $WAIT_SECONDS seconds after the download ended, so the stop was held"
wait "$restart" || fail "systemctl restart failed"
answered_200 "the GET made during the restart" "$restart_get" "$work/restart-get"
answered_200 "the PUT made during the restart" "$restart_put" "$work/restart-put"
[ "$(curl --fail --silent --show-error "$base/nar/$RESTART_PUT_NAR")" = "$BODY" ] ||
  fail "the PUT made during the restart did not reach the store"
restart_log=$(sudo journalctl -u nova-cache.service --since "$since" --no-pager)
if grep -q -e 'Failed with result' -e 'Killing' <<< "$restart_log"; then
  fail "systemd killed the server during the restart"
fi
pass "a restart under a download refuses the port at once, answers a GET and a PUT made meanwhile, and ends without a kill"

systemd-analyze security nova-cache.service --no-pager | tail -n 1
