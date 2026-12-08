Basic state machine (DOT to stdout)
  $ cat > simple.fpp <<EOF
  > state machine M {
  >   signal s
  >   initial enter S
  >   state S { on s enter S }
  > }
  > EOF
  $ ofpp dot simple.fpp
  digraph "M" {
    compound=true;
    rankdir=TB;
    bgcolor=white;
    pad="0.4";
    node [fontname="Helvetica" fontsize=11];
    edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
    "__init__" [shape=circle width=0.25 fixedsize=true style=filled fillcolor="#1a1a2e" label=""];
    "S" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label="S"];
    "__init__" -> "S";
    "S" -> "S" [label=<<b>s</b>>];
  }

State machine whose body is in an included file
  $ cat > simple.fppi <<EOF
  > signal s
  > initial enter S
  > state S { on s enter S }
  > EOF
  $ cat > simple-inc.fpp <<EOF
  > state machine M {
  >   include "simple.fppi"
  > }
  > EOF
  $ ofpp dot simple-inc.fpp
  digraph "M" {
    compound=true;
    rankdir=TB;
    bgcolor=white;
    pad="0.4";
    node [fontname="Helvetica" fontsize=11];
    edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
    "__init__" [shape=circle width=0.25 fixedsize=true style=filled fillcolor="#1a1a2e" label=""];
    "S" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label="S"];
    "__init__" -> "S";
    "S" -> "S" [label=<<b>s</b>>];
  }

Choice with guard and else
  $ cat > choice.fpp <<EOF
  > state machine M {
  >   guard g
  >   initial enter C
  >   state S
  >   choice C { if g enter S else enter S }
  > }
  > EOF
  $ ofpp dot choice.fpp
  digraph "M" {
    compound=true;
    rankdir=TB;
    bgcolor=white;
    pad="0.4";
    node [fontname="Helvetica" fontsize=11];
    edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
    "__init__" [shape=circle width=0.25 fixedsize=true style=filled fillcolor="#1a1a2e" label=""];
    "S" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label="S"];
    "C" [shape=diamond style=filled fillcolor="#fff8e1" color="#f9ab00" fontcolor="#1a1a2e" label="C"];
    "__init__" -> "C";
    "__e0" [shape=plaintext fontcolor="#1a1a2e" fontname="Helvetica" fontsize=9 label=<[ g ]>];
    "C" -> "__e0" [arrowhead=none];
    "__e0" -> "S";
    "__e1" [shape=plaintext fontcolor="#1a1a2e" fontname="Helvetica" fontsize=9 label=<<b>else</b>>];
    "C" -> "__e1" [arrowhead=none];
    "__e1" -> "S";
  }

Hierarchical state machine
  $ cat > hier.fpp <<EOF
  > state machine M {
  >   signal s1
  >   signal s2
  >   initial enter P
  >   state P {
  >     on s1 enter P
  >     initial enter A
  >     state A { on s2 enter B }
  >     state B
  >   }
  > }
  > EOF
  $ ofpp dot hier.fpp
  digraph "M" {
    compound=true;
    rankdir=TB;
    bgcolor=white;
    pad="0.4";
    node [fontname="Helvetica" fontsize=11];
    edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
    "__init__" [shape=circle width=0.25 fixedsize=true style=filled fillcolor="#1a1a2e" label=""];
    subgraph "cluster_P" {
      label="P";
      style="rounded,filled";
      fillcolor="#f8f9fa";
      color="#5f6368";
      fontname="Helvetica";
      "P.__anchor__" [shape=point style=invis width=0.01 label=""];
      "P.A" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label="A"];
      "P.B" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label="B"];
      "P.__init__" [shape=circle width=0.25 fixedsize=true style=filled fillcolor="#1a1a2e" label=""];
    }
    "__init__" -> "P.__anchor__" [lhead="cluster_P"];
    "__e0" [shape=plaintext fontcolor="#1a1a2e" fontname="Helvetica" fontsize=9 label=<<b>s2</b>>];
    "P.A" -> "__e0" [arrowhead=none];
    "__e0" -> "P.B";
    "P.__init__" -> "P.A";
    "P.__anchor__" -> "P.__anchor__" [label=<<b>s1</b>>];
  }

A target is the innermost state of its name: the edge from A.C.D goes to A.Y
  $ cat > inner.fpp <<EOF
  > state machine M {
  >   signal go
  >   initial enter A
  >   state A {
  >     initial enter C
  >     state C {
  >       initial enter D
  >       state D { on go enter Y }
  >     }
  >     state Y
  >   }
  >   state Y
  > }
  > EOF
  $ ofpp dot inner.fpp | grep -e '->'
    "__init__" -> "A.__anchor__" [lhead="cluster_A"];
    "A.C.D" -> "__e0" [arrowhead=none];
    "__e0" -> "A.Y";
    "A.C.__init__" -> "A.C.D";
    "A.__init__" -> "A.C.__anchor__" [lhead="cluster_A.C"];

External state machine (no body) produces no output
  $ cat > ext.fpp <<EOF
  > state machine M
  > EOF
  $ ofpp dot ext.fpp

Filter by SM name
  $ cat > multi.fpp <<EOF
  > state machine A {
  >   initial enter S
  >   state S
  > }
  > state machine B {
  >   initial enter T
  >   state T
  > }
  > EOF
  $ ofpp dot --sm B multi.fpp
  digraph "B" {
    compound=true;
    rankdir=TB;
    bgcolor=white;
    pad="0.4";
    node [fontname="Helvetica" fontsize=11];
    edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
    "__init__" [shape=circle width=0.25 fixedsize=true style=filled fillcolor="#1a1a2e" label=""];
    "T" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label="T"];
    "__init__" -> "T";
  }

Structured edge labels with guard and actions
  $ cat > guarded.fpp <<EOF
  > state machine M {
  >   action a1
  >   action a2
  >   guard g
  >   signal s
  >   initial enter S1
  >   state S1 { on s if g do { a1, a2 } enter S2 }
  >   state S2 { on s do { a1 } enter S1 }
  > }
  > EOF
  $ ofpp dot guarded.fpp
  digraph "M" {
    compound=true;
    rankdir=TB;
    bgcolor=white;
    pad="0.4";
    node [fontname="Helvetica" fontsize=11];
    edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
    "__init__" [shape=circle width=0.25 fixedsize=true style=filled fillcolor="#1a1a2e" label=""];
    "S1" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label="S1"];
    "S2" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label="S2"];
    "__init__" -> "S1";
    "__e0" [shape=plaintext fontcolor="#1a1a2e" fontname="Helvetica" fontsize=9 label=<<b>s</b> [ g ] / a1, a2>];
    "S1" -> "__e0" [arrowhead=none];
    "__e0" -> "S2";
    "__e1" [shape=plaintext fontcolor="#1a1a2e" fontname="Helvetica" fontsize=9 label=<<b>s</b> / a1>];
    "S2" -> "__e1" [arrowhead=none];
    "__e1" -> "S1";
  }

Basic topology (DOT to stdout)
  $ cat > topo.fpp <<EOF
  > port Data
  > active component Sender { output port out: Data }
  > passive component Receiver { sync input port inp: Data }
  > instance s: Sender base id 0x100
  > instance r: Receiver base id 0x200
  > topology T {
  >   instance s
  >   instance r
  >   connections C { s.out -> r.inp }
  > }
  > EOF
  $ ofpp dot --topology T topo.fpp
  digraph "T" {
    compound=true;
    rankdir=LR;
    bgcolor=white;
    pad="0.4";
    node [fontname="Helvetica" fontsize=11];
    edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
    "s" [shape=box style="rounded,filled" fillcolor="#dcedc8" color="#558b2f" fontcolor="#1a1a2e" label=<s<br/><font point-size="9">&lt;Sender&gt;</font>>];
    "r" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label=<r<br/><font point-size="9">&lt;Receiver&gt;</font>>];
    "s" -> "r" [label=<out → inp> fontsize=9];
  }

Filter by --topology name
  $ cat > both.fpp <<EOF
  > state machine M {
  >   initial enter S
  >   state S
  > }
  > port Data
  > active component Sender { output port out: Data }
  > passive component Receiver { sync input port inp: Data }
  > instance s: Sender base id 0x100
  > instance r: Receiver base id 0x200
  > topology T {
  >   instance s
  >   instance r
  >   connections C { s.out -> r.inp }
  > }
  > EOF
  $ ofpp dot --topology T both.fpp | grep -c "digraph"
  1
  $ ofpp dot --topology T both.fpp | grep "digraph"
  digraph "T" {

File with both SM and topology renders both by default
  $ ofpp dot both.fpp | grep -c "digraph"
  2

Multi-file topology with import shows sub-topology connections
  $ cat > defs.fpp <<EOF
  > port Data
  > active component A { output port out: Data; sync input port provide: Data }
  > passive component B { sync input port inp: Data }
  > instance a: A base id 0x100
  > instance b: B base id 0x200
  > topology Sub {
  >   instance a
  >   instance b
  >   connections C { a.out -> b.inp }
  > }
  > EOF
  $ cat > parent.fpp <<EOF
  > active component D { output port data: Data; sync input port provide: Data }
  > instance d: D base id 0x300
  > topology Parent {
  >   import Sub
  >   instance d
  >   connections C { d.data -> a.provide }
  > }
  > EOF
  $ ofpp dot --topology Parent defs.fpp parent.fpp | grep -c '\->'
  2

Topology that a template expansion defines, with the instance of its argument
  $ cat > tmpl.fpp <<EOF
  > port Data
  > active component Sender { output port out: Data }
  > passive component Receiver { sync input port inp: Data }
  > instance s: Sender base id 0x100
  > instance r: Receiver base id 0x200
  > interface Sink { sync input port inp: Data }
  > module template Pipe(instance sink: Sink) {
  >   topology T {
  >     instance s
  >     instance sink
  >     connections C { s.out -> sink.inp }
  >   }
  > }
  > expand Pipe(instance r)
  > EOF
  $ ofpp dot --topology T tmpl.fpp
  digraph "T" {
    compound=true;
    rankdir=LR;
    bgcolor=white;
    pad="0.4";
    node [fontname="Helvetica" fontsize=11];
    edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
    "s" [shape=box style="rounded,filled" fillcolor="#dcedc8" color="#558b2f" fontcolor="#1a1a2e" label=<s<br/><font point-size="9">&lt;Sender&gt;</font>>];
    "r" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label=<r<br/><font point-size="9">&lt;Receiver&gt;</font>>];
    "s" -> "r" [label=<out → inp> fontsize=9];
  }
