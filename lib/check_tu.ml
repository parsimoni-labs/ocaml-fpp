let run ~unconnected ~sync_cycle ctx members =
  let tu_env = Topology.root ctx in
  let scope = [] in
  let redefs = Check_redef.run ~scope members in
  let syms = Check_sym.run ~scope tu_env members in
  let defs = Check_def.run ~scope tu_env members in
  let frameworks = Check_framework.run ~scope tu_env members in
  let comps = Check_comp.run ~scope tu_env members in
  let topos = Check_topo.run ~scope ~unconnected ~sync_cycle ctx members in
  redefs @ syms @ defs @ frameworks @ comps @ topos
