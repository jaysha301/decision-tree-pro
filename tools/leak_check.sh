#!/usr/bin/env bash
# Decision Tree Pro leak check. Run before EVERY push:  bash tools/leak_check.sh
# Scans the working tree (tracked + untracked, not ignored) AND the git history of the branch being landed
# (LEAK_REFS, default HEAD: every commit reachable from it; LEAK_REFS=--all scans every local ref).
# The log names files, lines and counts only; it never quotes the matching text.
# Fails (exit 1) on: credentials/tokens, rsconnect/ or .dcf files, .Renviron/.env,
# local paths, loopback IPs, e-mail addresses, and data files not listed in data/SOURCE.md.
set -u
cd "$(git rev-parse --show-toplevel)" || exit 2
LOG=${LEAK_LOG:-docs/leak_check.log}; mkdir -p "$(dirname "$LOG")"
DENY=local/denylist.txt   # gitignored; private fixed-string patterns, one per line
REFS=${LEAK_REFS:-HEAD}   # history scope: the branch being landed
fail=0; out=""
note() { out+="$1"$'\n'; }
SELF='^(tools/leak_check\.sh|docs/leak_check\.log)$'
# Patterns are split so this file does not match itself in history.
P_CRED='(gh''p_[A-Za-z0-9]{20,}|github_''pat_|AK''IA[0-9A-Z]{16}|-----BEGIN [A-Z ]*PRIVATE ''KEY-----|setAccount''Info|SHINYAPPS_(TOK''EN|SEC''RET)|xox[abp]-[A-Za-z0-9-]{10,}|(api[_-]?key|tok''en|sec''ret|pass''word)["'\'']?[[:space:]]*[:=][[:space:]]*["'\''][A-Za-z0-9/+_.-]{8,})'
P_PATH='(/work''space/|/ho''me/|/t''mp/|[A-Za-z]:[\\/]Users|C:/|/Us''ers/)'
P_IP='127\.0\.0''\.1'
P_MAIL='[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\.(com|org|net|edu|io|gov|co|us)\b'
P_PRIV='(glass''door)'
MAIL_OK='users\.noreply\.github\.com|example\.(com|org)'

files=$(git ls-files -co --exclude-standard | grep -Ev "$SELF")
scan_tree() {
  local label=$1 pat=$2 hits
  hits=$(echo "$files" | tr '\n' '\0' | xargs -0 grep -nIiE "$pat" 2>/dev/null | grep -Ev "$MAIL_OK" | cut -d: -f1-2 | head -20)
  if [ -n "$hits" ]; then fail=1; note "FAIL tree [$label]:"; note "$hits"; else note "ok   tree [$label]"; fi
}
scan_tree "credentials/tokens" "$P_CRED"
scan_tree "local paths" "$P_PATH"
scan_tree "loopback IP" "$P_IP"
scan_tree "e-mail addresses" "$P_MAIL"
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

# History
if git rev-parse --verify HEAD >/dev/null 2>&1; then
  hist_names=$(git log $REFS --pretty=format: --name-only | sort -u | grep -Ei '(^|/)rsconnect/|\.dcf$|(^|/)\.Renviron$|(^|/)\.env$|\.pem$|\.key$')
  if [ -n "$hist_names" ]; then fail=1; note "FAIL history [forbidden files ever committed]:"; note "$hist_names"; else note "ok   history [no rsconnect/, .dcf, .Renviron, .env, keys ever committed]"; fi
  for pair in "credentials/tokens|$P_CRED" "local paths|$P_PATH" "loopback IP|$P_IP" "private markers|$P_PRIV"; do
    label=${pair%%|*}; pat=${pair#*|}
    nh=$(git log $REFS -p --no-color -- . ':(exclude)tools/leak_check.sh' ':(exclude)docs/leak_check.log' | grep -E '^\+' | grep -ciE "$pat")
    if [ "$nh" != "0" ]; then fail=1; note "FAIL history [$label]: $nh added line(s) match (run git log -p to find them)"; else note "ok   history [$label]"; fi
  done
  mails=$(git log $REFS -p --no-color -- . ':(exclude)tools/leak_check.sh' ':(exclude)docs/leak_check.log' | grep -E '^\+' | grep -oiE "$P_MAIL" | grep -Evi "$MAIL_OK" | sort -u | head)
  authors=$(git log $REFS --format='%ae%n%ce' | sort -u | grep -Evi "$MAIL_OK")
  if [ -n "$mails$authors" ]; then fail=1; note "FAIL history [e-mail addresses]: $(echo "$mails" | grep -c .) address(es) in added lines, $(echo "$authors" | grep -c .) non-noreply author/committer identities"; else note "ok   history [no e-mail addresses; authors use noreply]"; fi
fi

# A log written before a commit describes HEAD plus the uncommitted changes that commit will contain; say so.
dirty=$(git status --porcelain 2>/dev/null | grep -v " $LOG\$" | head -1)
status=$([ $fail -eq 0 ] && echo PASS || echo FAIL)
{ echo "Decision Tree Pro leak check: $status"; if [ -n "$dirty" ]; then ref="parent: $(git rev-parse --short HEAD 2>/dev/null) (checked with uncommitted changes, before the commit that includes this log)"; else ref="commit: $(git rev-parse --short HEAD 2>/dev/null)"; fi; echo "date: $(date '+%Y-%m-%d %H:%M %Z')  $ref  history scope: $REFS"; echo "$out"; } | tee "$LOG"
exit $fail
