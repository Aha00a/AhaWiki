#!/usr/bin/env bash
# Renders every page of a site on two instances and says what differs: the check between the
# canary of a deploy and the instance still on the old code. See docs/ahawiki.net/'Dev Deploying'
# for where it sits in a deploy.
#
#   AHAWIKI_DEPLOY_HOST=<ssh host>  bash scripts/compare-instances.sh <old port> <new port> [site [paths file]]
#
# The site defaults to ahawiki.net, the wiki this repository mirrors. Its page list comes from
# the old instance's /api/pageNames, and each page's view and history are compared.
#
# With a paths file, those paths are compared and no others: one to a line, as the sweeps' files
# have them (/w/FrontPage), written as an address bar copies them -- a space as %20, letters
# outside ASCII escaped. Two things want it. A site too large to compare whole while a canary
# waits: aha00a.com, some four thousand pages in December 2026, took forty minutes. And the pages
# no list of saved pages has, which the engine makes up from a schema term
# (/w/schema:Movie:countryOfOrigin:KR): the whole-site comparison has never asked for one. Until
# 2026-12-25 the pages a change touched on the larger site were compared by a script written for
# the day, which is what this file was written to end. A line that is not such a path is refused
# before anything is asked: unescaped letters are answered 400 by both instances, alike, and that
# would read as «same».
#
# A path the old instance does not answer with 200 is listed apart, in either use. Both instances
# refusing it alike is «same», and says nothing about the page.
#
# The instances answer only on the server's loopback, so the fetching runs there, over one ssh
# connection. Loopback is always whitelisted, so hundreds of page requests do not trip the rate
# limiter the way they would from outside.
#
# Exit status: 0 when nothing changed, 1 when something did -- which may well be the change being
# deployed, so read the report -- and 2 when there is nothing to compare, such as both instances
# running the same release. A page whose only difference is the version its stylesheets and
# scripts are linked by (`?v=`, logics.PublicAsset) is counted apart and does not make it 1: the
# HTML says nothing new, the file behind the address did, and this does not read the file --
# compare-stylesheets.mjs and the harnesses do. Until 2026-12-21 such a page was «changed», so a
# deploy that changed a stylesheet called all 269 pages changed and ended in 1, the same as one
# that broke them, and the status could not be a gate.
#
# Until this existed each canary comparison was written again by hand, and the first attempt on
# 2026-09-26 called 226 of 231 pages different: the adjacent-pages graph draws a new UUID on every
# render. Most of what this script does is set aside what two renders of the same code already
# disagree on, so that what is left is what the deploy changed.

set -euo pipefail

HOST="${AHAWIKI_DEPLOY_HOST:-}"
[ -n "$HOST" ] || { echo "AHAWIKI_DEPLOY_HOST is not set. See docs/ahawiki.net/'Dev Deploying'." >&2; exit 2; }
[ $# -ge 2 ] && [ $# -le 4 ] || { echo "usage: bash scripts/compare-instances.sh <old port> <new port> [site [paths file]]" >&2; exit 2; }
OLD="$1"
NEW="$2"
SITE="${3:-ahawiki.net}"
PATHS_FILE="${4:-}"
# All three go into commands the server's shell reads, so they have to be what they claim to be.
[[ "$OLD" =~ ^[0-9]+$ && "$NEW" =~ ^[0-9]+$ && "$OLD" != "$NEW" ]] || { echo "the ports must be two different numbers" >&2; exit 2; }
[[ "$SITE" =~ ^[A-Za-z0-9.-]+(:[0-9]+)?$ ]] || { echo "not a host name: $SITE" >&2; exit 2; }

# The paths of a paths file, read before anything is asked of the server. Each has to be a path
# and nothing else, for two reasons. They are sent to the server's shell in a here-document, and
# a line that is the document's last would end it there, with the lines after it read as commands;
# a line that begins with a slash cannot be that one. And a path with a space or an unescaped
# letter is answered 400 by both instances alike, which the comparison would call «same».
given_paths=()
if [ -n "$PATHS_FILE" ]; then
  [ -r "$PATHS_FILE" ] || { echo "cannot read the paths file: $PATHS_FILE" >&2; exit 2; }
  while IFS= read -r line || [ -n "$line" ]; do
    line="${line%$'\r'}"
    [ -n "$line" ] || continue
    LC_ALL=C grep -q -x '/[!-~]*' <<< "$line" || {
      echo "not a path as an address bar copies it (it begins with / and has no space or unescaped letter): $line" >&2
      exit 2
    }
    given_paths+=("$line")
  done < "$PATHS_FILE"
  [ "${#given_paths[@]}" -gt 0 ] || { echo "the paths file names no path: $PATHS_FILE" >&2; exit 2; }
fi

# Runs on the server: reads URL paths on stdin and compares what the two ports render for each.
compare_on_server() {
  local old=$1 new=$2 site=$3 path n=0 key verdict
  # Not local: the EXIT trap runs after this function has returned, and a local would be gone by
  # then, leaving the directory behind on the server.
  work=$(mktemp -d) || return 2
  trap 'rm -rf "$work"' EXIT
  cd "$work" || return 2

  # Two renders of the same code already differ in these, so every render has them taken out:
  # every id a template draws fresh on each render is a new UUID (UuidUtil.newString -- the
  # adjacent-pages graph, Kanban, Gantt, maps), an S3 presigned URL carries the moment it was
  # signed, and a template edit moves blank lines and doubled spaces around. An id in any other
  # form, or anything else drawn at random, makes its page differ from itself and drops it from
  # the comparison: maps had both, a dashless id and randomly moved markers, until 2026-10-03.
  #
  # And one thing two instances differ in whatever their code: when each was started, which
  # [[Uptime]] writes. A site with it in its footer has it on every page, and since 2026-12-19
  # each process draws the footer for itself (AhaWikiCache.Footer) -- so every page read
  # «changed» on every deploy, and a deploy that changes nothing looked like one that changed
  # them all. Seen on the first deploy after that day's: 269 of 274.
  canon() {
    sed -E -e 's/[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}/UUID/g' \
           -e 's/(X-Amz-[A-Za-z]+=)[^&"]*/\1SIGNED/g' \
           -e 's/(class="Macro InlineMacro Uptime">)[^<]*/\1STARTED/g' \
           -e 's/[[:space:]]+/ /g' -e 's/> />/g; s/ </</g' -e 's/^ //; s/ $//' -e '/^$/d'
  }
  # The render, and the status it was answered with in `status`.
  fetch() {
    : > raw
    curl -s --max-time 60 -H "Host: $site" -o raw -w '%{http_code}' "http://127.0.0.1:$1$2" > status
    canon < raw
  }

  # An asset's address with its version taken out: `?v=` and the ten hex digits of its sha1.
  unversioned() { sed -E 's/\?v=[0-9a-f]{10}/?v=VERSION/g' "$1"; }
  # The asset addresses that moved between the renders in a and c, whatever else did, gathered
  # once for the report.
  note_assets() { diff a c | grep '^[<>]' | grep -F '?v=' >> assetlines || true; }

  # The old port twice and the new one once. A page the old code renders two ways already says
  # nothing about the new code, so it is set aside rather than called changed. Prints the name of
  # the file the path belongs in, and leaves the renders in a, b and c, and in au, bu and cu
  # without their assets' versions when the versions had to be told from the rest.
  #
  # A path the old instance does not answer with 200 is noted. Two instances that refuse it alike
  # are «same», which says nothing about the page: a name mistyped in a paths file was 404 twice.
  classify() {
    local render
    fetch "$old" "$1" > a
    [ "$(cat status)" = 200 ] || echo "$(cat status) $1" >> unanswered
    fetch "$old" "$1" > b
    fetch "$new" "$1" > c
    if cmp -s a c || cmp -s b c; then echo same; return; fi
    for render in a b c; do unversioned "$render" > "${render}u"; done
    if cmp -s au cu || cmp -s bu cu; then echo assets
    elif ! cmp -s au bu; then echo varies
    else echo differs
    fi
  }

  : > same; : > varies; : > differs; : > settled; : > changed; : > assets; : > assetlines; : > unanswered
  mkdir changes
  while IFS= read -r path; do
    [ -n "$path" ] || continue
    n=$((n + 1))
    verdict=$(classify "$path")
    echo "$path" >> "$verdict"
    [ "$verdict" != assets ] || note_assets
  done

  # A page can change between the fetches, and the fetches are what changes it: one view in ten
  # has the page calculated again when its last calculation is more than a day old, which writes
  # its description and its similar pages anew. So every difference is looked at once more before
  # it counts. Seen on 2026-09-26, on three pages. The pause is for a short list, whose second
  # look would come before the calculation is done: of the 28,217 in the month to 2026-12-27 half
  # took a sixth of a second, and 59 took more than five.
  #
  # Only what differs in more than its assets' versions comes to a second look. Until 2026-12-27
  # the versions were taken out here and not before, so a deploy that changed a stylesheet sent
  # every page to it. That took twice as long; and a page calculated in the middle of its second
  # look was called changed, as MacroKbd was that day, for a deploy of one line of CSS.
  [ ! -s differs ] || sleep 5
  while IFS= read -r path; do
    verdict=$(classify "$path")
    case $verdict in
      same) echo "$path" >> settled ;;
      assets) note_assets; echo "$path" >> assets ;;
      varies) echo "$path" >> varies ;;
      differs)
        note_assets
        # Grouped by what changed, so a change every page shares prints once. A page's own name
        # is left out of the key: the page view's script tag carries it (data-page-name), so a
        # change to that script made a group of every page -- 133 groups for one change on
        # 2026-12-01, 2 with the name left out. What is printed for a group is still its first
        # page's hunk, name and all, with the asset versions taken out, which are reported apart.
        diff au cu | grep '^[<>]' > hunk || true
        key=$(sed -E 's/data-page-name="[^"]*"/data-page-name=""/g' hunk | md5sum | cut -c1-12)
        [ -e "changes/$key" ] || cp hunk "changes/$key"
        echo "$key $path" >> changed
        ;;
    esac
  done < differs

  echo "$n paths on $site: $(wc -l < same) same, $(wc -l < settled) same on a second look," \
       "$(wc -l < varies) differ between two renders of the old code," \
       "$(wc -l < assets) differ only in their assets' versions, $(wc -l < changed) changed"

  if [ -s assetlines ]; then
    echo
    echo "assets whose version changed -- what is in them is for compare-stylesheets.mjs and the harnesses:"
    sort -u assetlines | head -20 | cut -c1-200 | sed 's/^/  /'
  fi

  # A path is looked at a second time when it differs, so it may be noted twice.
  if [ -s unanswered ]; then
    sort -u unanswered > refused
    echo
    echo "$(wc -l < refused) path(s) the old instance did not answer with 200 -- «same» for one says only that both refuse it alike:"
    head -20 refused | cut -c1-200 | sed 's/^/  /'
    [ "$(wc -l < refused)" -le 20 ] || echo "  ..."
  fi

  if [ -s varies ]; then
    echo
    echo "differ between two renders of the old code, so they say nothing about the new one:"
    sed 's/^/  /' varies
  fi

  if [ -s changed ]; then
    echo
    echo "changed, grouped by what changed ('<' is the old port, '>' the new):"
    cut -d' ' -f1 changed | sort | uniq -c | sort -rn | while read -r count key; do
      echo "  on $count path(s): $(grep "^$key " changed | cut -d' ' -f2- | head -3 | paste -sd' ')$([ "$count" -gt 3 ] && echo ' ...')"
      head -20 "changes/$key" | cut -c1-200 | sed 's/^/      /'
    done
    return 1
  fi
  return 0
}

# Which release each instance started from. The unit's working directory is `current`, resolved
# when the process started, so it names the release even after `current` has moved on.
# Each line carries its port, so an instance that cannot be read leaves its own line empty
# instead of shifting the other one into its place.
releases=$(ssh "$HOST" "for p in $OLD $NEW; do echo \"\$p \$(sudo -n readlink -f /proc/\$(systemctl show ahawiki@\$p -p MainPID --value)/cwd)\"; done") || true
old_release=$(awk -v p="$OLD" '$1 == p { print $2 }' <<< "$releases")
new_release=$(awk -v p="$NEW" '$1 == p { print $2 }' <<< "$releases")
echo "old $OLD: ${old_release:-?}"
echo "new $NEW: ${new_release:-?}"
if [ -z "$old_release" ] || [ -z "$new_release" ]; then
  echo "could not tell which release an instance runs" >&2
  exit 2
fi
if [ "$old_release" = "$new_release" ]; then
  echo "both run the same release, so there is nothing to compare" >&2
  exit 2
fi

if [ -n "$PATHS_FILE" ]; then
  paths=("${given_paths[@]}")
else
  page_names=$(ssh "$HOST" "curl -s --max-time 60 -H 'Host: $SITE' http://127.0.0.1:$OLD/api/pageNames") || true
  [ -n "$page_names" ] || { echo "$OLD did not answer /api/pageNames for $SITE" >&2; exit 2; }
  mapfile -t paths < <(node -e '
    const names = JSON.parse(require("fs").readFileSync(0, "utf8"));
    for (const n of names) console.log("/w/" + encodeURIComponent(n));
    for (const n of names) console.log("/w/" + encodeURIComponent(n) + "?action=history");
  ' <<< "$page_names")
  [ "${#paths[@]}" -gt 0 ] || { echo "the old instance listed no pages for $SITE" >&2; exit 2; }
fi

# The paths go in a quoted here-document so the server's shell reads them as data, not code.
{
  declare -f compare_on_server
  printf "compare_on_server %q %q %q <<'PATHS'\n" "$OLD" "$NEW" "$SITE"
  printf '%s\n' "${paths[@]}"
  echo PATHS
} | ssh "$HOST" bash -s
