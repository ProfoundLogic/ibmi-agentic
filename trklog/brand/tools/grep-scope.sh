#!/usr/bin/env bash
# Grep-level proof that theme.css has no unscoped selectors (complements tools/check-theme.js).
cd "$(dirname "$0")/.."
STRIP=$(perl -0pe 's{/\*.*?\*/}{ " " x length($&) =~ s/[^\n]//gr }gse' theme.css)   # drop comments, keep line numbers
SEL='^\s*[^@/*[:space:]}][^;]*(\{|,)\s*$|^\s*[^@/*[:space:]}][^{;]*\{[^}]*\}\s*$'
echo "selector lines in theme.css:            $(grep -cE "$SEL" <<<"$STRIP")"
echo "  ...starting with .arco-app:           $(grep -E "$SEL" <<<"$STRIP" | grep -cE '^\s*\.arco-app')"
echo "  ...NOT starting with .arco-app:"
grep -nE "$SEL" <<<"$STRIP" | grep -vE '^[0-9]+:\s*\.arco-app' || echo "      (none)"
echo "universal selectors (*) or bare pseudo-class descendants (' :x'):"
grep -nE "$SEL" <<<"$STRIP" | sed -E 's/\{.*//; s/\[[^]]*\]/[]/g' | grep -E '\*|[[:space:]>+~]:[a-z]' || echo "      (none)"
echo "html / body / :root / * selectors, position:fixed, vh units:"
grep -nE '(^|[[:space:],>~+(])(html|body|:root)([[:space:],.:#{[]|$)|position:\s*fixed|[0-9]d?vh\b|^\s*\*\s*[{,]' <<<"$STRIP" || echo "      (none)"
