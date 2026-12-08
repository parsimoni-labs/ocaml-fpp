ofpp dot -o renders through Graphviz's dot, which must be installed with
its plugins configured.

  $ cat > simple.fpp <<EOF
  > state machine M {
  >   signal s
  >   initial enter S
  >   state S { on s enter S }
  > }
  > EOF

Render to PNG via -o
  $ ofpp dot -o sm.png simple.fpp
  $ test -f sm.png && echo "PNG created"
  PNG created

Render to SVG via -o
  $ ofpp dot -o sm.svg simple.fpp
  $ test -f sm.svg && echo "SVG created"
  SVG created

DOT output compiles for all upstream state machines
  $ for f in "$TESTDIR"/../upstream/fpp-check/state_machine/*.fpp "$TESTDIR"/../upstream/fpp-check/state_machine/*/*.fpp; do
  >   dotout=$(ofpp dot "$f" 2>/dev/null)
  >   if [ -n "$dotout" ]; then
  >     echo "$dotout" | dot -Tsvg -o /dev/null 2>/dev/null || echo "FAIL: $(basename $f)"
  >   fi
  > done
