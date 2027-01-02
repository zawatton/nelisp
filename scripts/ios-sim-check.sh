#!/bin/sh
# Checks for the artifacts of scripts/nelisp-ios-sim-emit.el.  Needs an
# arm64 Mac with Xcode; every check is required.
#
#   sh scripts/ios-sim-check.sh DIR
set -eu

dir="${1:-dist/ios-simulator}"
[ "$(uname -s)" = "Darwin" ] || { echo "FAIL: requires macOS" >&2; exit 1; }
dir=$(cd "$dir" && pwd)
udid=""
log="$dir/run.log"

cleanup() {
  if [ -n "$udid" ]; then
    xcrun simctl shutdown "$udid" >/dev/null 2>&1 || true
    echo "simulator shut down"
  fi
}
trap cleanup EXIT

# expect STATUS TEXT COMMAND...: run COMMAND, require its exit status and
# a line equal to TEXT in its output.
expect() {
  want=$1
  text=$2
  shift 2
  st=0
  "$@" >"$log" 2>&1 || st=$?
  cat "$log"
  echo "exit status: $st (expected $want)"
  [ "$st" -eq "$want" ] || { echo "FAIL: wrong exit status" >&2; exit 1; }
  grep -qxF "$text" "$log" || { echo "FAIL: missing line: $text" >&2; exit 1; }
}

echo "== host =="
uname -m
sw_vers
xcodebuild -version

chmod +x "$dir/macos-hello" "$dir/sim-hello" "$dir/sim-exit7" "$dir/ios-hello"

echo "== ad-hoc codesign =="
codesign -f -s - "$dir/macos-hello" "$dir/sim-hello" "$dir/sim-exit7" "$dir/ios-hello"
codesign -v "$dir/macos-hello" "$dir/sim-hello" "$dir/sim-exit7" "$dir/ios-hello"

echo "== load commands and fixups =="
# platform NUMBER NAME FILE
platform() {
  otool -l "$3" >"$log"
  grep -A4 LC_BUILD_VERSION "$log"
  grep -Eq "^ *platform ($1|$2)\$" "$log" || { echo "FAIL: $3 is not platform $2" >&2; exit 1; }
}
platform 1 MACOS "$dir/macos-hello"
platform 7 IOSSIMULATOR "$dir/sim-hello"
platform 2 IOS "$dir/ios-hello"
for f in macos-hello sim-hello ios-hello; do
  echo "-- $f"
  xcrun dyld_info -fixups "$dir/$f" >"$log"
  cat "$log"
  for sym in _write _exit; do
    grep -Eq "bind .*$sym\$" "$log" || { echo "FAIL: $f has no bind of $sym" >&2; exit 1; }
  done
done
echo "PASS: structure (ios device variant is checked this far only)"

echo "== macOS: dyld binds write and exit =="
expect 42 "hello from NeLisp on macOS" "$dir/macos-hello"
echo "PASS: macos-hello"

echo "== iOS Simulator =="
udid=$(xcrun simctl list devices available -j | python3 -c '
import json, sys
devices = json.load(sys.stdin)["devices"]
for runtime in sorted(devices, reverse=True):
    if ".iOS-" in runtime:
        for d in devices[runtime]:
            if d["name"].startswith("iPhone"):
                sys.stderr.write("%s: %s\n" % (runtime, d["name"]))
                print(d["udid"])
                sys.exit(0)
sys.exit("no available iPhone simulator")
')
xcrun simctl boot "$udid"
xcrun simctl bootstatus "$udid" -b

expect 42 "hello from NeLisp on the iOS Simulator" \
  xcrun simctl spawn "$udid" "$dir/sim-hello"
echo "PASS: sim-hello exited 42 in the iOS Simulator"

echo "== negative check: another status must be seen as itself =="
expect 7 "NeLisp negative check" xcrun simctl spawn "$udid" "$dir/sim-exit7"
echo "PASS: sim-exit7 exited 7, so a wrong status is detected"

echo "ios-sim: ALL REQUIRED CHECKS PASSED"
