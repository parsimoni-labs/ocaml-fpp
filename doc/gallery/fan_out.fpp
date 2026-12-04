@ Fan-out: one signal leads through a chain of choices to many targets.
state machine FanOut {
  action log
  guard hot
  guard cold
  guard windy
  guard rainy
  signal weather
  initial enter Center
  state Center { on weather do { log } enter IsHot }
  choice IsHot { if hot enter Hot else enter IsCold }
  choice IsCold { if cold enter Cold else enter IsWindy }
  choice IsWindy { if windy enter Windy else enter IsRainy }
  choice IsRainy { if rainy enter Rainy else enter Center }
  state Hot { on weather enter Center }
  state Cold { on weather enter Center }
  state Windy { on weather enter Center }
  state Rainy { on weather enter Center }
}
