#!/bin/sh
# Copies DLMAPS to a Symbolics Lisp machine running Genera, over FTP:
#
#   src/genera-upload.sh ADDRESS [DIRECTORY]       e.g.  src/genera-upload.sh 192.168.1.15
#   src/genera-upload.sh --stage LOCAL-DIRECTORY
#
# --stage writes the same files, with the same names and contents, below a local
# directory instead (for a distribution, see Symbolics-XL1200-Programs).
# DIRECTORY defaults to >lispm>dlmaps> on the machine's LMFS (the home directory
# of the LISP-MACHINE user).  The Lisp sources go over (about 220 files), and the
# maps small.sqd and va4.sqd; not the test data below prover/dl-benchmark-suite
# and query/test-cases, nor the large .map files.  Everything goes in ASCII mode,
# so that the line ends become Genera's Return character; the files with old
# Macintosh line ends (CR) get Unix ones first.  The maps have the byte 89 (hex)
# for "sz", which is a control character for Genera: it becomes "ss".  Genera's
# fonts have no ISO Latin-1 umlauts either, so in the Lisp files (comments and
# the German query descriptions) they become ae, oe, ue and ss.
#
# One FTP connection per file, at 64 KB/s and a second apart.  The MiSTer
# XL1200 core crashes ("Lisp stopped itself") at about the 92nd FTP connection
# after a boot, and also when files come in fast, so the script stops after
# BUDGET connections (default 70; BUDGET=0 for no limit) and says how to go on
# after rebooting the machine:  FROM=N src/genera-upload.sh ADDRESS  skips the
# first N files.  Set ONLY to a list of files (paths below src/) to copy just
# those, e.g. ONLY="prover/tools.lisp".
set -e
STAGE=
if [ "$1" = --stage ]; then STAGE=${2:?usage: $0 --stage LOCAL-DIRECTORY}; BUDGET=0; fi
HOST=${1:?usage: $0 ADDRESS [DIRECTORY]}
DIR=${2:->lispm>dlmaps>}
[ -n "$STAGE" ] && DIR=
SRC=$(cd "$(dirname "$0")" && pwd)
BUDGET=${BUDGET:-70}
FROM=${FROM:-0}
FTP="curl -sS -P - -u lisp-machine:x --limit-rate 64k --max-time 300"
url() { printf 'ftp://%s/%s' "$HOST" "$(printf '%s' "$1" | sed 's/>/%3E/g')"; }
send() {   # send TARGET: standard input to the machine's file TARGET (or below $STAGE)
  if [ -n "$STAGE" ]; then
    f="$STAGE/$(printf '%s' "$1" | tr '>' '/')"; mkdir -p "$(dirname "$f")"; cat > "$f"
  else
    $FTP -B --crlf -T - "$(url "$1")"; sleep 1
  fi
}
connections=0
connect() {   # count a connection; stop when the budget is used up
  connections=$((connections + 1))
  if [ "$BUDGET" -gt 0 ] && [ "$connections" -gt "$BUDGET" ]; then
    echo "Stopped after $BUDGET FTP connections: reboot the machine, log in, then go on with"
    echo "  FROM=$1 $0 $HOST '$DIR'"
    exit 2
  fi
}
put() {   # put PATH-BELOW-SRC
  d=$(dirname "$1"); n=$(basename "$1" | tr 'A-Z' 'a-z')
  if [ "$d" = . ]; then target="$DIR$n"; else target="$DIR$(echo "$d" | tr '/A-Z' '>a-z')>$n"; fi
  case "$1" in
    *.sqd) LC_ALL=C sed 's/\x89/ss/g' < "$SRC/$1" | tr '\r' '\n' ;;
    *)     LC_ALL=C sed 's/\xe4/ae/g; s/\xf6/oe/g; s/\xfc/ue/g; s/\xc4/Ae/g; s/\xd6/Oe/g; s/\xdc/Ue/g; s/\xdf/ss/g' \
             < "$SRC/$1" | tr '\r' '\n' ;;
  esac | send "$target"
}
cd "$SRC"
if [ -n "$ONLY" ]; then
  for f in $ONLY; do connect 0; put "$f"; done
  echo "Copied $ONLY to $HOST:$DIR"; exit 0
fi
if [ "$FROM" -eq 0 ] && [ -z "$STAGE" ]; then
  for d in "" basic-graph geometry graph-visualizer lracer map-viewer maps ontology persistence \
           prover "prover>dl-benchmark-suite" query spatial-substrate sqd tables \
           thematic-substrate tools; do
    connect 0
    $FTP -Q "MKD $DIR${d:+$d>}" "ftp://$HOST/" -o /dev/null 2>/dev/null || true
    sleep 1
  done
fi
i=0
for f in *.lisp basic-graph/*.lisp geometry/*.lisp graph-visualizer/*.lisp lracer/*.lisp \
         map-viewer/*.lisp ontology/*.lisp persistence/*.lisp prover/*.lisp \
         prover/dl-benchmark-suite/*.lisp query/*.lisp spatial-substrate/*.lisp sqd/*.lisp \
         tables/*.lisp thematic-substrate/*.lisp tools/*.lisp maps/small.sqd maps/va4.sqd; do
  if [ "$i" -ge "$FROM" ]; then connect "$i"; put "$f"; echo "$i $f"; fi
  i=$((i + 1))
done
echo "DLMAPS copied to ${STAGE:-$HOST:$DIR}"
