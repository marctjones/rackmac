#!/bin/bash
# VoiceOver reads Rackmac (rackmac #967):   rackmac-shell/tests/screen-readers/voiceover.sh OUT [document ...]
# The documents are those of steps.rkt. As Rally's rally-tests/screen-readers/voiceover.sh, which has this for a window of its own.
# Only for a machine that is thrown away, such as GitHub's: it lets scripts control VoiceOver and the keyboard in macOS's privacy
# database, and it refuses to run anywhere else. The settings are those that Guidepup's setup (MIT, github.com/guidepup/setup) found.
set -u
[ "${GITHUB_ACTIONS:-}" = true ] || { echo "This changes macOS's privacy settings, so it runs on GitHub's machines only."; exit 1; }
here=$(cd "$(dirname "$0")" && pwd)
out=$1; shift; [ $# -gt 0 ] || set -- note word sheet slides pdf settings permission picture
work=$(mktemp -d); export RACKMAC_TEST_PERSON=$work/person; mkdir "$RACKMAC_TEST_PERSON"; trap 'kill $(jobs -p) 2>/dev/null' EXIT
sw_vers; csrutil status

now=$(date +%s)
allow() {       # service, who, and whom it may control, or nothing
  local to=${3:-UNUSED} type=NULL; [ -z "${3:-}" ] || type=0
  echo "INSERT OR REPLACE INTO access (service,client,client_type,auth_value,auth_reason,auth_version,indirect_object_identifier_type,indirect_object_identifier,flags,last_modified,boot_uuid,last_reminded) VALUES ('$1','$2',1,2,3,1,$type,'$to',0,$now,'UNUSED',$now);"
}
{ for who in /bin/bash /usr/bin/osascript /usr/local/opt/runner/runprovisioner.sh /usr/local/opt/runner/provisioner/provisioner /opt/hca/hosted-compute-agent /opt/hca/start_hca.sh; do
    allow kTCCServicePostEvent $who; allow kTCCServiceAccessibility $who; allow kTCCServiceScreenCapture $who
    allow kTCCServiceAppleEvents $who com.apple.systemevents; allow kTCCServiceAppleEvents $who com.apple.VoiceOver
  done; } >"$work/allow.sql"
for db in "$HOME/Library/Application Support/com.apple.TCC/TCC.db" "/Library/Application Support/com.apple.TCC/TCC.db"; do
  sudo sqlite3 -bail "$db" ".read $work/allow.sql" && echo "allowed in $db"
done
sleep 2
defaults write com.apple.VoiceOver4/default SCREnableAppleScript -bool true
defaults write com.apple.VoiceOverTraining doNotShowSplashScreen -bool true
sudo sh -c 'printf a >/private/var/db/Accessibility/.VoiceOverAppleScriptEnabled' && echo "scripts may control VoiceOver"

/System/Library/CoreServices/VoiceOver.app/Contents/MacOS/VoiceOverStarter &
for _ in $(seq 30); do
  osascript -e 'tell application "VoiceOver" to return content of last phrase' 2>"$work/err.txt" && break
  sleep 2
done
cat "$work/err.txt"
# each phrase that is new, a line each: VoiceOver tells only the last one
osascript -e 'set old to ""
repeat
  try
    tell application "VoiceOver" to set p to content of last phrase
    if p is not old then
      log p
      set old to p
    end if
  end try
  delay 0.03
end repeat' 2>"$work/heard.txt" &
# What rackmac.rkt wants pressed, a file for each. It is pressed from here, since what a program with a window of its own starts would be asked for a permission that
# nobody is there to give.
export RACKMAC_PRESSES=$work/presses; mkdir "$RACKMAC_PRESSES"
{ n=0; while true; do
    if [ -f "$RACKMAC_PRESSES/$n.scpt" ]; then osascript "$RACKMAC_PRESSES/$n.scpt"; touch "$RACKMAC_PRESSES/$n.done"; n=$((n + 1)); else sleep 0.03; fi
  done; } &
sleep 3
for document in "$@"; do racket "$here/rackmac.rkt" voiceover "$work/heard.txt" "$out" "$document"; screencapture -x "$out-$document.png" || true; done
cp "$work/heard.txt" "$out.heard"
pkill -f VoiceOver.app/Contents/MacOS/VoiceOver
true
