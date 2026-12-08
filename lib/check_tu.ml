let run ~unconnected ~sync_cycle tu_env members =
  let scope = "<tu>" in
  let redefs = Check_redef.run ~scope members in
  let syms = Check_sym.run ~scope tu_env members in
  let defs = Check_def.run ~scope tu_env members in
  let frameworks = Check_framework.run ~scope tu_env members in
  let comps = Check_comp.run ~scope tu_env members in
  let topos = Check_topo.run ~scope ~unconnected ~sync_cycle tu_env members in
  redefs @ syms @ defs @ frameworks @ comps @ topos
