@ Self-loops: a state with many do-actions on different signals.
state machine SelfLoops {
  action process
  action validate
  action retry
  guard ok
  signal tick
  signal ping
  signal poll
  initial enter Busy
  state Busy {
    on tick enter Tick
    on ping do { validate } enter Busy
    on poll do { retry, process } enter Busy
  }
  choice Tick { if ok do { process } enter Busy else enter Done }
  state Done
}
