#!/usr/bin/env bash
# Move the test host's checkout of the bot repository to the commit the Fund pins, and start the test host service
# at it (docs/deploy.md, "The checkout follows REVIEWER_SHA"). Run as root, by hand or by the timer
# dfreview-host-follow.timer, which setup.sh service installs and leaves off.
#
#   sandbox/host/follow-pin.sh           move the checkout, install its packages and start the service
#   sandbox/host/follow-pin.sh --check   read only: where the checkout is against the pin
#
# It prints one line that says what it did, or why it did nothing. What git, npm and systemctl say, the files a stop
# lists and the service's last lines after a start go to stderr. It exits with
#   0  the checkout is at the pin and clean, and the service runs at it;
#   3  the service is stopped and waits for the operator: the move changes files of sandbox/, and this host's
#      parts are not set up for the checkout's commit yet;
#   1  nothing was moved, or nothing was started, and the line says why;
#   2  an argument it does not know.
#
# The pin is REVIEWER_SHA as dfreview-review.yml sets it on the main of the Fund repository the service's settings
# name, read with the checkout's own reviewerSha() (src/host/run.ts), the function the service reads it with. The
# checkout moves only to a commit of the bot repository's main, named in full and fetched with no tag, that holds
# this script to run: from a commit without it, no run could move the checkout on.
#
# A move that changes sandbox/ stops and disables the service, since this host's parts are then those of the commit
# the checkout left. That commit is recorded in /etc/dfreview/parts-commit before the checkout moves, and only when
# the file is absent. While the file is there, every run lists the changes from the commit it names, stops the
# service again and enables nothing. docs/deploy.md says what applies each change, and its last step removes the
# file.
#
# A run of the timer prints into its unit's journal, where the operator who applies those changes does not look. Its
# unit sets DFREVIEW_FOLLOW_TIMER=1, and while the file is there such a run moves the checkout to no other pin, so
# that the files to apply stay the ones a run listed. It says which commit the Fund pins by then; a run by hand moves
# the checkout to it.
#
# The service is started only from a checkout its own checkoutState() calls clean: started from another, it takes
# no plan until it is restarted. /etc/dfreview/followed-commit names the commit the last run left this host at, so a
# run that finds nothing new installs and restarts nothing: a restart fails the plans that are running.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
REPO=$(cd "$HERE/../.." && pwd)
# shellcheck source=lib.sh
. "$HERE/lib.sh"
NODE=${NODE:-node}
UNIT=dfreview-host.service
# the commit this host's parts were set up for, while a stop is pending
PARTS=/etc/dfreview/parts-commit
# the commit the last run left this host at
DONE=/etc/dfreview/followed-commit
FULL='^[0-9a-f]{40}$'

# stdout is the one line's: whatever a command prints goes to stderr
exec 3>&1 >&2
said=0
trap '[ $said = 1 ] || echo "Not finished: an error ended this run, and the messages above say where." >&3' EXIT

# The run's one line, and its exit code.
end() {
  said=1
  echo "$2" >&3
  exit "$1"
}

# The commit the Fund pins: REVIEWER_SHA of its review workflow on main as the checkout's own reviewerSha() reads it,
# so this script and the service take the same line, and both take none from a file with YAML its lines do not show.
# It prints nothing when the file sets no such pin, and fails when the file could not be fetched whole.
fund_pin() {
  local fund
  fund=$(host_setting DFREVIEW_HOST_REPOSITORY)
  [[ ${fund:=canton-foundation/canton-dev-fund} =~ ^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+$ ]] || return 1
  curl -sSf --max-time 60 "https://raw.githubusercontent.com/$fund/refs/heads/main/.github/workflows/dfreview-review.yml" |
    "$NODE" --input-type=module -e "import { readFileSync } from 'node:fs'; import { reviewerSha } from './src/host/run.ts'; console.log(reviewerSha(readFileSync(0, 'utf8')) ?? '')"
}

# Why the service would take no plan from the checkout as it is now, in the words of its own checkoutState()
# (src/host/run.ts): a change, a file git neither tracks nor ignores, a file it ignores other than node_modules/ at
# the root, or a tracked file git is told not to look at. It prints nothing when the checkout is clean.
unclean() {
  "$NODE" --input-type=module -e "import { checkoutState } from './src/host/run.ts'; const s = await checkoutState('.'); console.log(s.problem ?? (!s.clean ? 'it has changes or files that git does not ignore' : s.hidden ? 'it has ' + s.hidden : ''))"
}

# Writes the record of the commit this host's parts were set up for, in a folder of root's alone, and says whether
# the record now holds it.
record() {
  local dir
  dir=$(dirname "$PARTS")
  [ -d "$dir" ] || install -d -m 0700 "$dir" || return 1
  (echo "$1" > "$PARTS") 2>/dev/null || return 1
  [ "$(cat "$PARTS" 2>/dev/null)" = "$1" ]
}

# The commit the record of a stop names, when it names a commit of this checkout by its full SHA. An empty record, as
# a write cut short leaves it, other text, a name of git and the start of a SHA name none.
parts_base() {
  local base
  base=$(head -n 1 "$PARTS" 2>/dev/null) || return 1
  [[ $base =~ $FULL ]] && git cat-file -e "$base^{commit}" 2>/dev/null || return 1
  echo "$base"
}

# A stop, new or pending: the service is stopped and disabled, so that neither a plan nor a reboot finds it running
# on parts the checkout's commit does not hold, and the checkout's packages are installed for the operator's steps.
# The line of a stop ends with what a run of the timer that left the checkout where it is has to add.
stopped() {
  local pin=$1 last=$2 moved=$3 held=$4 base
  systemctl disable --now "$UNIT" || end 1 "At $pin, the checkout's commit, but systemctl could not stop the service, which must not run before this host is set up for that commit: its message above says why."
  if [ $moved = 1 ] || [ "$last" != "$pin" ] || [ ! -d node_modules ]; then
    npm ci --omit=dev --ignore-scripts || end 1 "The service is stopped until this host is set up for $pin, the checkout's commit, and npm ci failed: its message above says why. Run this command again."
    echo "$pin" > "$DONE" || echo "follow-pin.sh: $DONE could not be written, so the next run installs again" >&2
  fi
  base=$(parts_base) || end 3 "The service stays stopped: $PARTS does not name a commit of this checkout, so the files of sandbox/ that $pin, the checkout's commit, changes from the commit this host's parts were set up for cannot be listed. Set this host up for $pin as docs/deploy.md says for every file of sandbox/; its last step removes $PARTS. Then run this command again.$held"
  if git diff --quiet "$base" "$pin" -- sandbox/; then
    end 3 "The service stays stopped: $PARTS says this host's parts were set up for $base, and $pin, the checkout's commit, changes no file of sandbox/ from it. Remove that file as docs/deploy.md's last step says, then run this command again.$held"
  fi
  said=1
  echo "The service is stopped: this host's parts were set up for $base, and $pin, the checkout's commit, changes these files of sandbox/. Apply each change to this host as docs/deploy.md says; its last step removes $PARTS. Then run this command again.$held" >&3
  # in the operator's terminal git would page a long list and wait
  git --no-pager diff --stat "$base" "$pin" -- sandbox/
  exit 3
}

main() {
  local check=0 old pin last='' why at base tree held='' moved=0 wrote=0 installed=0
  case "$#:${1:-}" in
    0:) ;;
    1:--check) check=1 ;;
    *)
      said=1
      sed -n '2,35p' "$0"
      exit 2
      ;;
  esac
  cd "$REPO"
  if [ $check = 0 ]; then
    # one run at a time: two would move the checkout and install over each other. The lock is on the checkout's
    # folder, and ends with the run that holds it
    exec 9< "$REPO"
    flock -n 9 || end 1 "Not run: another run of this command has not finished."
  fi
  if ! old=$(git rev-parse --verify --quiet 'HEAD^{commit}'); then
    [ $check = 0 ] || end 1 "The commit of the checkout $REPO cannot be read."
    end 1 "Not moved: the commit of the checkout $REPO cannot be read."
  fi
  pin=$(fund_pin) || pin=
  if ! [[ $pin =~ $FULL ]] || [[ $pin =~ ^0+$ ]]; then
    [ $check = 0 ] || end 1 "The Fund's dfreview-review.yml on main pins no commit the host takes, or it could not be read."
    end 1 "Not moved: the Fund's dfreview-review.yml on main pins no commit the host takes, or it could not be read."
  fi
  if [ $check = 1 ]; then
    [ "$old" = "$pin" ] || end 1 "The checkout is at $old, and the Fund pins $pin: sandbox/host/follow-pin.sh moves it."
    if [ -e "$PARTS" ]; then
      # the record as a run reads it: one that names no commit stops the service until every file of sandbox/ is set up
      base=$(parts_base) || end 3 "The checkout is at $pin, the commit the Fund pins, and the service is stopped until this host is set up for it as docs/deploy.md says for every file of sandbox/: $PARTS does not name a commit of this checkout."
      end 3 "The checkout is at $pin, the commit the Fund pins, and the service is stopped until this host is set up for it: $PARTS names $base, the commit its parts were set up for."
    fi
    why=$(unclean) || why='its state could not be read'
    [ -z "$why" ] || end 1 "The checkout is at $pin, the commit the Fund pins, but it is not clean ($why): the service takes no plan from it."
    end 0 "The checkout is at $pin, the commit the Fund pins, and clean."
  fi

  if [ -r "$DONE" ]; then last=$(head -n 1 "$DONE") || last=; fi
  # a run of the timer prints into its unit's journal, where the operator who applies a stop does not look: a move to
  # another pin there would change the files to apply with no sign of it. So while a stop is pending such a run
  # leaves the checkout where it is, and is from here on the run of a host whose pin is the checkout's commit: it
  # stops the service again, and its line names the commit the Fund pins. Once the record is gone the next run moves
  # the checkout, and that move is a stop of its own when it changes sandbox/
  if [ "${DFREVIEW_FOLLOW_TIMER:-}" = 1 ] && [ -e "$PARTS" ] && [ "$old" != "$pin" ]; then
    held=" The Fund now pins $pin. While $PARTS is there, the timer's runs leave the checkout at the commit this host is being set up for; a run of this command by hand moves it to that pin."
    pin=$old
  fi
  # a commit this command has not brought the host to must be one of the bot repository's main: the Fund's update
  # takes only one, and only those had a review and the tests
  if [ "$old" != "$pin" ] || [ "$last" != "$pin" ]; then
    # git tidies the repository before the fetch ends, not behind it: a process left behind would hold this run's lock
    if ! git -c gc.autoDetach=false fetch --quiet --no-tags origin +refs/heads/main:refs/remotes/origin/main "$pin" || ! git merge-base --is-ancestor "$pin" refs/remotes/origin/main; then
      end 1 "Not moved: $pin is not a commit of the bot repository's main, or it could not be fetched."
    fi
  fi
  # at a commit without this script, as each one from before it is, the timer's unit would have nothing to run, and
  # the operator no command that moves the checkout on or starts the service after a stop
  if [ "$old" != "$pin" ]; then
    tree=$(git ls-tree "$pin" -- sandbox/host/follow-pin.sh) || tree=
    [[ $tree == '100755 blob '* ]] || end 1 "Not moved: $pin has no sandbox/host/follow-pin.sh to run, so neither the timer nor this command could move the checkout on from it."
  fi
  # a move that changes sandbox/ is a stop. Its record is written before the checkout moves: without it the next run
  # would find no change of sandbox/ from the checkout's commit, and start the service on the parts the old one left
  if [ ! -e "$PARTS" ] && ! git diff --quiet "$old" "$pin" -- sandbox/; then
    record "$old" || end 1 "Not moved: $PARTS could not be written. It must name $old, the commit this host's parts were set up for, before the checkout moves to $pin, which changes files of sandbox/."
    wrote=1
  fi
  if [ "$old" != "$pin" ]; then
    if ! git checkout --quiet --detach "$pin"; then
      # whether the checkout moved is where it is now, not git's exit code: a post-checkout hook runs after the move,
      # and its failure is git's own
      at=$(git rev-parse --verify --quiet 'HEAD^{commit}') || at=
      if [ "$at" = "$old" ]; then
        # no move, so no stop: a record written for it would stop the service at the next pin, whatever that changes
        [ $wrote = 0 ] || rm -f "$PARTS"
        end 1 "Not moved: git could not check out $pin; its message above says why."
      fi
      # a record written for the move stays: at another commit than the old one, the parts may not be the checkout's
      [ "$at" = "$pin" ] || end 1 "Not finished: git ended with an error and left the checkout at ${at:-a commit that cannot be read}, neither at $old, where it was, nor at $pin; its message above says why."
      echo "follow-pin.sh: git ended with an error after it moved the checkout to $pin; its message above says why" >&2
    fi
    moved=1
  fi
  if [ -e "$PARTS" ]; then stopped "$pin" "$last" $moved "$held"; fi

  # the packages are the checkout's commit's: installed after every move, and when the last run did not get this far
  if [ $moved = 1 ] || [ "$last" != "$pin" ] || [ ! -d node_modules ]; then
    npm ci --omit=dev --ignore-scripts || end 1 "At $pin, the commit the Fund pins, but npm ci failed, and its message above says why: the service is not restarted, and takes no plan until a run of this command gets through."
    installed=1
  fi
  why=$(unclean) || why='its state could not be read'
  if [ -n "$why" ]; then
    # the service may start again by itself while the checkout is like this, and then takes no plan until it is
    # restarted: with the record gone, the next run that finds the checkout clean installs and restarts
    rm -f "$DONE"
    end 1 "At $pin, the commit the Fund pins, but the checkout is not clean ($why): the service takes no plan from it, and is not started from it. Clean it up; the next run of this command restarts the service."
  fi
  if [ $moved = 0 ] && [ "$last" = "$pin" ] && systemctl is-enabled --quiet "$UNIT" && systemctl is-active --quiet "$UNIT"; then
    # installed here, the packages were gone. The service imports none itself, and each plan's run imports them anew
    [ $installed = 0 ] || end 0 "At $pin, the commit the Fund pins, and the service runs at it: its packages were not there, and are installed again."
    end 0 "At $pin, the commit the Fund pins, and the service runs at it: nothing to do."
  fi
  # the record of this start is written before it and named after it: a run that cannot write it starts nothing,
  # since every later run would restart the service again. A folder in the record's place would take the new record
  # into itself, where no run reads it
  [ -d "$(dirname "$DONE")" ] || install -d -m 0700 "$(dirname "$DONE")" || true
  { [ ! -d "$DONE" ] && (echo "$pin" > "$DONE.new") 2>/dev/null; } || end 1 "At $pin, the commit the Fund pins, but $DONE could not be written: the service is not restarted, since every later run would restart it again."
  if ! systemctl enable --quiet "$UNIT" || ! systemctl restart "$UNIT"; then
    rm -f "$DONE.new"
    end 1 "At $pin, the commit the Fund pins, but systemctl could not start the service: its message above says why."
  fi
  mv "$DONE.new" "$DONE"
  # systemd counts the unit as started once its process is: one that cannot read its settings or its key ends at once.
  # What the service said since is shown: the key it signs with and the commit it runs plans from, or why it ended
  sleep 3
  journalctl -u "$UNIT" -n 5 --no-pager || true
  systemctl is-active --quiet "$UNIT" || end 1 "At $pin, the commit the Fund pins, but the service did not stay up after its start: its last lines above, from journalctl -u $UNIT, say why."
  [ $moved = 0 ] || end 0 "Moved from $old to $pin, the commit the Fund pins, and restarted the service at it."
  end 0 "At $pin, the commit the Fund pins: restarted the service at it."
}

# git checkout replaces this file: bash has read all of it, and the end of the run, before the checkout moves
main "$@"; exit
