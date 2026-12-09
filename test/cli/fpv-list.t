ofpp fpv --list prints the name of each topology that --topology selects,
at any depth of modules, one per line, instead of their JSON.

  $ cat > topos.fpp <<EOF
  > port P
  > passive component C { output port o: P; sync input port i: P }
  > instance c1: C base id 0x100
  > topology T { instance c1 }
  > module M {
  >   topology U { instance c1 }
  > }
  > EOF
  $ ofpp fpv --list topos.fpp
  T
  U
  $ ofpp fpv --list --topology U topos.fpp
  U
