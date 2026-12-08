(** fprime-visual rendering.

    [Fpv] formats FPP topologies as the JSON of
    {{:https://github.com/fprime-community/fprime-visual}fprime-visual}, the
    browser-based topology visualiser of F Prime. Instances sit in columns by
    longest path, and connections refer to instances and ports by index.

    {2 Example}

    {[
    let tu =
      Fpp.parse_string
        {|port P
            passive component C {
              output port out: P
              sync input port in: P
            }
            instance a: C base id 0x100
            instance b: C base id 0x200
            topology T {
              instance a
              instance b
              connections Direct { a.out -> b.in }
            }|}

    let json =
      Fmt.str "%a" (Fpp.Fpv.pp_topology tu) (List.hd (Fpp.topologies tu))

    let lines = List.map String.trim (String.split_on_char '\n' json)
    let () = assert (List.mem {|"instanceName": "b",|} lines)

    let () =
      assert (List.mem {|"connections": [[[0, 0, 0, 0], [1, 0, 0, 0]]]|} lines)
    ]} *)

val pp_topology : Ast.translation_unit -> Ast.def_topology Fmt.t
(** [pp_topology tu] formats a topology of [tu], its imports resolved, as
    fprime-visual JSON. It holds the connections of all the graphs of the
    topology, those that its pattern graphs make included, with the port numbers
    that FPP gives them, and the instances that these connections reach. *)
