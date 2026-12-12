#!/usr/bin/env bash
# Signing in, end to end: krisis as built (`lake build`) against scripts/fake-idp.py, both on
# loopback, driven by curl with a cookie jar. Prints one line per step and exits 1 if a step
# did not go as it should.
set -u
here=$(cd "$(dirname "$0")" && pwd)
bin="$here/../.lake/build/bin/krisis"
dir=$(mktemp -d)
K=http://127.0.0.1:18097
failed=0
pids=()
trap 'kill "${pids[@]}" 2>/dev/null; rm -rf "$dir"' EXIT

start() {  # $1: the sub the provider signs in
  kill "${pids[@]}" 2>/dev/null
  sleep 0.3
  rm -f "$dir"/k.db* "$dir/jar"
  python3 -I "$here/fake-idp.py" 18098 "$1" &
  pids=($!)
  cat > "$dir/c.json" <<JSON
{"port": 18097, "dbPath": "$dir/k.db", "staticDir": "$here/../static", "publicOrigin": "$K",
 "oidc": {"issuer": "http://127.0.0.1:18098", "clientId": "krisis", "owners": ["owner-sub"]}}
JSON
  "$bin" serve --config "$dir/c.json" 2> "$dir/log" &
  pids+=($!)
  sleep 1.5
}
c() { curl -s -b "$dir/jar" -c "$dir/jar" "$@"; }
expect() {  # $1: step, $2: wanted, $3: got
  if [ "$2" = "$3" ]; then echo "ok    $1"; else echo "FAIL  $1: wanted $2, got $3"; failed=1; fi
}
signin() {  # the whole flow in this jar; prints the callback's status
  local l cb
  l=$(c -o /dev/null -w '%{redirect_url}' "$K/login")
  cb=$(c -o /dev/null -w '%{redirect_url}' "$l")
  echo "$cb" > "$dir/cb"
  c -o /dev/null -w '%{http_code}' "$cb"
}

start owner-sub
expect "no session: 401" 401 "$(c -o /dev/null -w '%{http_code}' $K/api/decisions)"
expect "and it names /login" '"/login"' "$(c $K/api/decisions | sed 's/.*"signIn":\([^}]*\)}.*/\1/')"
expect "the owner signs in" 302 "$(signin)"
expect "the list, by session" 200 "$(c -o /dev/null -w '%{http_code}' $K/api/decisions)"
expect "the callback a second time" 400 "$(c -o /dev/null -w '%{http_code}' "$(cat "$dir/cb")")"
expect "a change without Origin" 403 "$(c -o /dev/null -w '%{http_code}' -X POST \
  -H 'Content-Type: application/json' -d '{}' $K/api/decisions/x/answer)"
expect "a change from another site" 403 "$(c -o /dev/null -w '%{http_code}' -X POST \
  -H 'Origin: https://evil.example' -H 'Content-Type: application/json' -d '{}' \
  $K/api/decisions/x/answer)"
expect "a change from the page" 404 "$(c -o /dev/null -w '%{http_code}' -X POST -H "Origin: $K" \
  -H 'Content-Type: application/json' -d '{"revision":1,"answer":"x"}' $K/api/decisions/x/answer)"
expect "a bad token beside the session" 401 "$(c -o /dev/null -w '%{http_code}' \
  -H 'Authorization: Bearer stale' $K/api/decisions)"
expect "signing out" 200 "$(c -o /dev/null -w '%{http_code}' -X DELETE -H "Origin: $K" \
  $K/api/session)"
expect "and then" 401 "$(c -o /dev/null -w '%{http_code}' $K/api/decisions)"

# Another browser's answer, and one with a state of nobody's.
l=$(curl -s -o /dev/null -w '%{redirect_url}' "$K/login")
cb=$(curl -s -o /dev/null -w '%{redirect_url}' "$l")
expect "another browser's callback" 400 "$(c -o /dev/null -w '%{http_code}' "$cb")"
c -o /dev/null "$K/login"
expect "a forged state" 400 "$(c -o /dev/null -w '%{http_code}' "$K/callback?code=x&state=forged")"
expect "spends the sign-in" 0 "$(grep -c krisis_login "$dir/jar")"
c -o /dev/null "$K/login"
expect "the provider's error, not its words" "Signing in did not work: the identity provider said an error" \
  "$(c "$K/callback?state=$(sed -n 's/.*krisis_login\t\([^.]*\)\..*/\1/p' "$dir/jar")&error=Call%20us" | head -1)"

# Many sign-ins started by others do not crowd out the owner's.
rm -f "$dir/jar"
l=$(c -o /dev/null -w '%{redirect_url}' "$K/login")
for _ in $(seq 150); do curl -s -o /dev/null "$K/login"; done
cb=$(c -o /dev/null -w '%{redirect_url}' "$l")
expect "the owner's sign-in after 150 others" 302 "$(c -o /dev/null -w '%{http_code}' "$cb")"

start someone-else
expect "someone else signs in" 403 "$(signin)"
expect "and has no session" 401 "$(c -o /dev/null -w '%{http_code}' $K/api/decisions)"
expect "and is told their sub" 1 "$(grep -c 'refused: someone-else is not an owner' "$dir/log")"

# An owner taken out of the configuration is signed out with it.
start owner-sub
signin > /dev/null
kill "${pids[1]}"
sleep 0.3
sed -i 's/"owners": \["owner-sub"\]/"owners": ["another"]/' "$dir/c.json"
"$bin" serve --config "$dir/c.json" 2>> "$dir/log" &
pids[1]=$!
sleep 1.5
expect "a session of an owner no longer" 401 "$(c -o /dev/null -w '%{http_code}' $K/api/decisions)"

exit "$failed"
