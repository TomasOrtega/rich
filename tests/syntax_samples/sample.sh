#!/usr/bin/env bash
# Deploy script
set -euo pipefail
NAME="${1:-world}"
readonly LOG=/tmp/deploy.log
greet() {
    local who=$1
    echo "Hello, $who! Today is $(date +%A)" >> "$LOG"
    printf '%s\n' 'single quoted $not_expanded'
}
for f in *.txt; do
    if [[ -f "$f" && $f != "skip.txt" ]]; then
        wc -l "$f" | awk '{print $1}'
    elif [ -d "$f" ]; then continue
    fi
done
case "$NAME" in
  world|earth) greet "$NAME" ;;
  *) echo "unknown: ${NAME^^}" ;;
esac
cat <<HEREDOC
value: $((1 + 2 * 3))
HEREDOC
arr=(one two three); echo "${arr[@]}" ${#arr[@]}
exit 0
