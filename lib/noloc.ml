let mapper = { Ast.default_mapper with location = (fun _ -> Ast.dummy_loc) }

let translation_unit (tu : Ast.translation_unit) : Ast.translation_unit =
  {
    tu_members =
      Ast.map_members mapper (mapper.module_member mapper) tu.tu_members;
  }

let topology_members ms =
  Ast.map_members mapper (mapper.topology_member mapper) ms
