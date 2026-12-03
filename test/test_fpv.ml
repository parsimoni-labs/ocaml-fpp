(** Tests for {!Fpp.Fpv}: topology to F Prime Visual JSON rendering. *)

let parse s =
  match Fpp.parse_string s with
  | tu -> tu
  | exception Fpp.Parse_error e ->
      Alcotest.failf "parse error: %a" Fpp.pp_error e

let component =
  {|
  port P
  passive component C {
    output port out: P
    sync input port in: P
  }
  instance a: C base id 0x100
  instance b: C base id 0x200
  instance c: C base id 0x300
|}

(* The JSON [Fpv] renders for the only topology of [component ^ s], with its
   whitespace removed: no name in these models holds a space. *)
let render s =
  let tu = parse (component ^ s) in
  let topo =
    match Fpp.topologies tu with
    | [ t ] -> t
    | ts -> Alcotest.failf "expected one topology, got %d" (List.length ts)
  in
  let json = Fmt.str "%a" (Fpp.Fpv.pp_topology tu) topo in
  String.concat "" (String.split_on_char ' ' json)
  |> String.split_on_char '\n' |> String.concat ""

let instance name ~ins ~outs =
  let ports ps =
    String.concat ","
      (List.map
         (fun (p, n) ->
           Fmt.str {|{"name":"%s","portNumbers":[%s]}|} p
             (String.concat "," (List.init n string_of_int)))
         ps)
  in
  Fmt.str {|{"instanceName":"%s","inputPorts":[%s],"outputPorts":[%s]}|} name
    (ports ins) (ports outs)

let test_layers () =
  let got =
    render
      {|
  topology T {
    instance a
    instance b
    instance c
    connections Direct {
      a.out -> b.in
      b.out -> c.in
    }
  }
|}
  in
  let want =
    Fmt.str {|{"columns":[[%s],[%s],[%s]],"connections":[%s,%s]}|}
      (instance "a" ~ins:[] ~outs:[ ("out", 1) ])
      (instance "b" ~ins:[ ("in", 1) ] ~outs:[ ("out", 1) ])
      (instance "c" ~ins:[ ("in", 1) ] ~outs:[])
      "[[0,0,0,0],[1,0,0,0]]" "[[1,0,0,0],[2,0,0,0]]"
  in
  Alcotest.(check string) "one column per layer" want got

let test_unconnected_left_out () =
  let got =
    render
      {|
  topology T {
    instance a
    instance b
    instance c
    connections Direct { a.out -> b.in }
  }
|}
  in
  let want =
    Fmt.str {|{"columns":[[%s],[%s]],"connections":[%s]}|}
      (instance "a" ~ins:[] ~outs:[ ("out", 1) ])
      (instance "b" ~ins:[ ("in", 1) ] ~outs:[])
      "[[0,0,0,0],[1,0,0,0]]"
  in
  Alcotest.(check string) "c is not rendered" want got

let test_port_numbers () =
  let got =
    render
      {|
  topology T {
    instance a
    instance b
    connections Direct {
      a.out -> b.in
      a.out -> b.in
    }
  }
|}
  in
  let want =
    Fmt.str {|{"columns":[[%s],[%s]],"connections":[%s,%s]}|}
      (instance "a" ~ins:[] ~outs:[ ("out", 2) ])
      (instance "b" ~ins:[ ("in", 2) ] ~outs:[])
      "[[0,0,0,0],[1,0,0,0]]" "[[0,0,0,1],[1,0,0,1]]"
  in
  Alcotest.(check string) "each use of a port gets the next number" want got

let suite =
  ( "fpv",
    [
      Alcotest.test_case "layers" `Quick test_layers;
      Alcotest.test_case "unconnected instance" `Quick test_unconnected_left_out;
      Alcotest.test_case "port numbers" `Quick test_port_numbers;
    ] )
