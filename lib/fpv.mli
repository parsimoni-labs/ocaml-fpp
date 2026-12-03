(** FPP topology to F Prime Visual JSON.

    Produces JSON files compatible with
    {{:https://github.com/fprime-community/fprime-visual}fprime-visual}, the
    browser-based topology visualiser for F Prime. Component instances are
    assigned to columns via longest-path layering, with their ports and
    connections encoded as index-based tuples.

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
(** [pp_topology tu] is a pretty-printer for topology definitions as
    FPV-compatible JSON. The topology is flattened (imports resolved) before
    rendering. Instances are laid out in columns using longest-path layering;
    connections reference instances and ports by index. *)
