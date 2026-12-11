#!/usr/bin/env bash
# Decision Tree Pro leak check. Run before EVERY push:  bash tools/leak_check.sh
# Scans the working tree (tracked + untracked, not ignored) AND the git history of the branch being landed
# (LEAK_REFS, default HEAD: every commit reachable from it; LEAK_REFS=--all scans every local ref).
# This script and its log are scanned like every other file, in the tree and in history.
# The log names files, lines, commits and counts only; it never quotes the matching text.
# Fails (exit 1) on: credentials/tokens, rsconnect/ or .dcf files, .Renviron/.env,
# local paths, loopback IPs, e-mail addresses (any host other than the noreply/example allowlist,
# including hosts without a dot such as localhost), and data files not listed in data/SOURCE.md.
set -u
cd "$(git rev-parse --show-toplevel)" || exit 2
LOG=${LEAK_LOG:-docs/leak_check.log}; mkdir -p "$(dirname "$LOG")"
DENY=local/denylist.txt   # gitignored; private fixed-string patterns, one per line
REFS=${LEAK_REFS:-HEAD}   # history scope: the branch being landed
fail=0; out=""
note() { out+="$1"$'\n'; }
SCRIPT=tools/leak_check.sh
# Pattern-definition lines in this script carry the marker LEAKDEF and are the only lines skipped,
# and only inside this script, so the patterns can be written in one piece without matching themselves.
# Patterns are split anyway, as a second guard.
P_CRED='(gh''p_[A-Za-z0-9]{20,}|github_''pat_|AK''IA[0-9A-Z]{16}|-----BEGIN [A-Z ]*PRIVATE ''KEY-----|setAccount''Info|SHINYAPPS_(TOK''EN|SEC''RET)|xox[abp]-[A-Za-z0-9-]{10,}|(api[_-]?key|tok''en|sec''ret|pass''word)["'\''"]?[[:space:]]*[:=][[:space:]]*["'\''"][A-Za-z0-9/+_.-]{8,})'   # LEAKDEF
P_PATH='(/work''space/|/ho''me/|/t''mp/|[A-Za-z]:[\\/]Users|C:/|/Us''ers/)'   # LEAKDEF
P_IP='127\.0\.0''\.1'   # LEAKDEF
# E-mail: a local part, then the at sign, then a host (with or without a dot, e.g. localhost).
P_MAIL='[A-Za-z0-9][A-Za-z0-9._%+-]*''@''[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?(\.[A-Za-z0-9-]+)*'   # LEAKDEF
P_PRIV='(glass''door)'   # LEAKDEF
MAIL_OK='@(users\.)?noreply\.github\.com$|@example\.(com|org)$'   # LEAKDEF

files=$(git ls-files -co --exclude-standard | grep -v '^local/')
# Print matching "file:line" locations (never the text). In this script, LEAKDEF lines are skipped.
tree_hits() {
  local pat=$1
  echo "$files" | tr '\n' '\0' | xargs -0 grep -nIiE "$pat" 2>/dev/null | awk -v s="$SCRIPT" '!(index($0, s ":") == 1 && $0 ~ /LEAKDEF$/)' 
}
scan_tree() {
  local label=$1 pat=$2 mail=${3:-} hits
  hits=$(tree_hits "$pat")
  if [ -n "$mail" ]; then
    # keep a location only if at least one address on that line is not allowlisted
    hits=$(echo "$hits" | while IFS= read -r loc; do
        [ -n "$loc" ] || continue
        f=${loc%%:*}; rest=${loc#*:}; ln=${rest%%:*}
        if sed -n "${ln}p" "$f" 2>/dev/null | grep -oiE "$pat" | grep -Eqvi "$MAIL_OK"; then echo "$loc" | cut -d: -f1-2; fi
      done)
  else
    hits=$(echo "$hits" | cut -d: -f1-2)
  fi
  hits=$(echo "$hits" | grep . | head -20)
  if [ -n "$hits" ]; then fail=1; note "FAIL tree [$label]:"; note "$hits"; else note "ok   tree [$label]"; fi
}
scan_tree "credentials/tokens" "$P_CRED"
scan_tree "local paths" "$P_PATH"
scan_tree "loopback IP" "$P_IP"
scan_tree "e-mail addresses" "$P_MAIL" mail
scan_tree "private/non-public markers" "$P_PRIV"

bad_names=$(echo "$files" | grep -Ei '(^|/)rsconnect/|\.dcf$|(^|/)\.Renviron$|(^|/)\.env$|\.pem$|\.key$|credentials')
if [ -n "$bad_names" ]; then fail=1; note "FAIL tree [forbidden files]:"; note "$bad_names"; else note "ok   tree [no rsconnect/, .dcf, .Renviron, .env, keys]"; fi

data_bad=""
for f in $(echo "$files" | grep -Ei '\.(csv|tsv|xlsx?|rds|rda|rdata|parquet|sav|dta|json|feather)$'); do
  base=$(basename "$f")
  case "$f" in docs/at_*_results*.csv) continue;; data/*|tests/fixtures/*) ;; *) data_bad+="$f (data file outside data/ or tests/fixtures/)"$'\n'; continue;; esac
  grep -qF "\`$base\`" data/SOURCE.md 2>/dev/null || { [[ "$f" == tests/fixtures/* ]] && grep -qF 'tests/fixtures/*_score_*.csv' data/SOURCE.md && [[ "$base" == *_score_* ]]; } || data_bad+="$f (not listed in data/SOURCE.md)"$'\n'
done
if [ -n "$data_bad" ]; then fail=1; note "FAIL tree [data files]:"; note "$data_bad"; else note "ok   tree [every data file is listed in data/SOURCE.md]"; fi

# Private patterns from the local denylist (never committed). Scans everything, this script included.
if [ -f "$DENY" ]; then
  # Lines starting with "re:" are case-sensitive extended regexes (use \b for word boundaries); all others are case-insensitive fixed strings.
  pats=$(mktemp); grep -vE '^[[:space:]]*(#|$)' "$DENY" | grep -v '^re:' > "$pats"
  rpats=$(mktemp); grep '^re:' "$DENY" | sed 's/^re://' > "$rpats"
  npat=$(( $(wc -l < "$pats") + $(wc -l < "$rpats") ))
  [ -s "$pats" ] || echo '@@never-matches-anything@@' > "$pats"; [ -s "$rpats" ] || echo '@@never-matches-anything@@' > "$rpats"
  tracked=$(git ls-files -co --exclude-standard | grep -v '^local/')
  hits=$( { echo "$tracked" | tr '\n' '\0' | xargs -0 grep -lIiF -f "$pats" 2>/dev/null; echo "$tracked" | tr '\n' '\0' | xargs -0 grep -lIE -f "$rpats" 2>/dev/null; } | sort -u | head -20)
  hist=$( { git log $REFS -p --no-color; git log $REFS --format='%an %ae %cn %ce %B'; } 2>/dev/null)
  hh=$(( $(echo "$hist" | grep -ciF -f "$pats") + $(echo "$hist" | grep -cE -f "$rpats") ))
  rm -f "$pats" "$rpats"
  if [ -n "$hits" ]; then fail=1; note "FAIL tree [local denylist, $npat pattern(s)] in files:"; note "$hits"; else note "ok   tree [local denylist, $npat pattern(s)]"; fi
  if [ "$hh" != "0" ]; then fail=1; note "FAIL history [local denylist]: $hh matching line(s)"; else note "ok   history [local denylist, $npat pattern(s)]"; fi
else
  note "WARN local/denylist.txt not present: private patterns were NOT checked"
fi

# History. Every file is scanned, this script and its log included.
# Emits "commit<TAB>file" for each added line that matches; LEAKDEF lines of this script are skipped.
hist_locs() {
  local pat=$1 mail=${2:-}
  # Stage 1: tag each added line with its commit and file. In this script, its own pattern-definition lines are dropped:
  # lines ending in the LEAKDEF marker, and older definition lines starting with P_<NAME>=, MAIL_OK= or SELF=.
  git log $REFS -p --no-color --format='COMMIT %h' 2>/dev/null | awk -v s="$SCRIPT" '
    /^COMMIT / { c = $2; f = ""; next }
    /^\+\+\+ / { f = substr($0, 5); sub(/^b\//, "", f); next }
    /^--- / { next }
    /^\+/ {
      line = substr($0, 2)
      if (f == s && (line ~ /LEAKDEF$/ || line ~ /^[[:space:]]*(P_[A-Z]+|MAIL_OK|SELF)=/)) next
      print "LOC\t" c "\t" f "\t" line
    }' | tagged_filter "$pat" "$mail" 3
}
# Reads tagged lines (LOC, commit, file, text) and prints "commit<TAB>file" for matches. grep does the matching (awk here is mawk).
tagged_filter() {
  local pat=$1 mail=$2 fld=$3
  if [ -z "$mail" ]; then
    grep -iE "$pat" | awk -F'\t' -v k="$fld" '{ printf "%s\t%s\n", $2, (k == 3 ? $3 : "(commit message)") }'
  else
    grep -iE "$pat" | while IFS= read -r row; do
      if printf '%s' "$row" | grep -oiE "$pat" | grep -Eqvi "$MAIL_OK"; then
        printf '%s\n' "$row" | awk -F'\t' -v k="$fld" '{ printf "%s\t%s\n", $2, (k == 3 ? $3 : "(commit message)") }'
      fi
    done
  fi
}
# Commit messages can carry text too; report the commit only.
hist_msg_locs() {
  local pat=$1 mail=${2:-}
  git log $REFS --format='COMMIT %h%n%B' 2>/dev/null | awk '
    /^COMMIT / { c = $2; next }
    { print "LOC\t" c "\tmsg\t" $0 }' | tagged_filter "$pat" "$mail" 0
}
summarize() { sort | uniq -c | awk '{ printf "  %s %s (%d added line(s))\n", $2, $3, $1 }' | head -20; }

if git rev-parse --verify HEAD >/dev/null 2>&1; then
  hist_names=$(git log $REFS --pretty=format: --name-only | sort -u | grep -Ei '(^|/)rsconnect/|\.dcf$|(^|/)\.Renviron$|(^|/)\.env$|\.pem$|\.key$')
  if [ -n "$hist_names" ]; then fail=1; note "FAIL history [forbidden files ever committed]:"; note "$hist_names"; else note "ok   history [no rsconnect/, .dcf, .Renviron, .env, keys ever committed]"; fi
  hist_check() {
    local label=$1 pat=$2 mail=${3:-}
    local locs ids
    locs=$( { hist_locs "$pat" "$mail"; hist_msg_locs "$pat" "$mail"; } | grep .)
    if [ -n "$mail" ]; then
      ids=$(git log $REFS --format='%h%x09author %ae%n%h%x09committer %ce' | LO="$MAIL_OK" awk -F'\t' 'BEGIN { ok = ENVIRON["LO"] } { split($2, p, " "); if (tolower(p[2]) !~ tolower(ok)) print "  " $1 " " p[1] " identity is not noreply" }' | sort -u | head -20)
      if [ -n "$locs$ids" ]; then
        fail=1; note "FAIL history [e-mail addresses], locations:"
        [ -n "$locs" ] && note "$(echo "$locs" | summarize)"
        [ -n "$ids" ] && note "$ids"
      else note "ok   history [no e-mail addresses; authors and committers use noreply]"; fi
    else
      if [ -n "$locs" ]; then fail=1; note "FAIL history [$label], locations:"; note "$(echo "$locs" | summarize)"; else note "ok   history [$label]"; fi
    fi
  }
  hist_check "credentials/tokens" "$P_CRED"
  hist_check "local paths" "$P_PATH"
  hist_check "loopback IP" "$P_IP"
  hist_check "private markers" "$P_PRIV"
  hist_check "e-mail addresses" "$P_MAIL" mail
fi

# A log written before a commit describes HEAD plus the uncommitted changes that commit will contain; say so.
dirty=$(git status --porcelain 2>/dev/null | grep -v " $LOG$" | head -1)
status=$([ $fail -eq 0 ] && echo PASS || echo FAIL)
{ echo "Decision Tree Pro leak check: $status"; if [ -n "$dirty" ]; then ref="parent: $(git rev-parse --short HEAD 2>/dev/null) (checked with uncommitted changes, before the commit that includes this log)"; else ref="commit: $(git rev-parse --short HEAD 2>/dev/null)"; fi; echo "date: $(date '+%Y-%m-%d %H:%M %Z')  $ref  history scope: $REFS"; echo "$out"; } | tee "$LOG"
exit $fail
