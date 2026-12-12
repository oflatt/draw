#!/bin/bash
# Fork-only: renders a real slideshow talk with a typeface that is not
# installed, once through the talk's own font loader and once through
# `add-font-file!`, and compares the results.
#
#   talk-test.sh <talk-dir> <font.ttf> <family> <work-dir>
#
# Expects `racket` to be using this checkout's draw-lib.
set -u
TALK=$1; FONT=$2; FAMILY=$3; WORK=$4
HERE=$(cd "$(dirname "$0")" && pwd)
PY=$(command -v python3 || command -v python)
RUN=""
if [ "$(uname -s)" = "Linux" ] && [ -z "${DISPLAY:-}" ]; then RUN="xvfb-run -a"; fi
ARGS="--widescreen --pdf -c -e"

rm -rf "$WORK"; mkdir -p "$WORK/base"
(cd "$TALK" && tar cf - --exclude=compiled --exclude='*.pdf' .) | (cd "$WORK/base" && tar xf -)
sed -i.bak "s/^def prose_font = .*/def prose_font = \"$FAMILY\"/" "$WORK/base/slidehelpers/deckstyle.rhm"
grep -n "^def prose_font" "$WORK/base/slidehelpers/deckstyle.rhm"

echo "=== compiling the talk"
(cd "$WORK/base" && raco make talk.rhm) || exit 1
cp -r "$WORK/base" "$WORK/own"
cp -r "$WORK/base" "$WORK/api"
cp "$FONT" "$WORK/own/slidehelpers/fonts/"

echo "=== 1. the talk's own loader, with the font file in its fonts folder"
(cd "$WORK/own" && $RUN racket talk.rhm $ARGS -o ../own.pdf); echo "exit $?"

echo "=== 2. no font file anywhere (the talk should refuse to start)"
(cd "$WORK/api" && PANGOCAIRO_BACKEND=${TALK_BACKEND:-} $RUN racket talk.rhm $ARGS -o ../none.pdf 2>&1 | head -4)
if [ -s "$WORK/none.pdf" ]; then echo "UNEXPECTED: rendered without the font"; NEG=fail; else echo "no PDF, as expected"; NEG=ok; fi

echo "=== 3. add-font-file! for that font and the talk's bundled fonts, before the talk is loaded"
(cd "$WORK/api" && TALK_FONT="$FONT" PANGOCAIRO_BACKEND=${TALK_BACKEND:-} $RUN racket \
   -e '(require racket/draw) (add-font-file! (getenv "TALK_FONT")) (for ([f (in-list (directory-list "slidehelpers/fonts" #:build? #t))]) (when (regexp-match? #rx"[.](ttf|otf)$" (path->string f)) (add-font-file! f)))' \
   -u talk.rhm $ARGS -o ../api.pdf); echo "exit $?"

echo "=== compare"
"$PY" "$HERE/compare-pdf.py" "$WORK/own.pdf" "$WORK/api.pdf" "$FAMILY" "$WORK/pages"
RESULT=$?
if [ "$NEG" != ok ]; then RESULT=1; fi
exit $RESULT
