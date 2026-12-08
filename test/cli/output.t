The file that -o names holds one diagram. When several are selected, the
command fails and writes nothing, rather than keeping only the last one.

  $ cat > two.fpp <<EOF
  > state machine A { initial enter S; state S }
  > state machine B { initial enter S; state S }
  > passive component C { output port o: P; sync input port i: P }
  > port P
  > instance c1: C base id 0x100
  > instance c2: C base id 0x200
  > topology T { instance c1; instance c2; connections G { c1.o -> c2.i } }
  > topology U { instance c1; instance c2; connections G { c2.o -> c1.i } }
  > EOF
  $ ofpp dot -o out.dot two.fpp
  ✗ out.dot holds one diagram, and 4 are selected: choose one with --sm or --topology
  [1]
  $ test -e out.dot
  [1]
  $ ofpp dot -o out.dot --sm B two.fpp
  $ grep -c 'B' out.dot
  2
  $ ofpp dot -o out.dot --topology U two.fpp
  $ grep -- '->' out.dot
    "c2" -> "c1" [label=<o → i> fontsize=9];
  $ ofpp fpv -o out.json two.fpp
  ✗ out.json holds one diagram, and 2 are selected: choose one with --topology
  [1]
  $ test -e out.json
  [1]
  $ ofpp fpv -o out.json --topology T two.fpp
  $ grep -c columns out.json
  1

With no diagram selected, -o is an error too.

  $ ofpp dot -o none.dot --sm Z two.fpp
  ✗ no diagram to write to none.dot
  [1]
  $ ofpp fpv -o none.json --topology Z two.fpp
  ✗ no diagram to write to none.json
  [1]
