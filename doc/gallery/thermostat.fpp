@ A thermostat controller with heating and cooling modes.
state machine Thermostat {

  action startHeating
  action startCooling
  action stopHvac
  action logTransition

  guard tooHot
  guard tooCold

  signal tempReading
  signal shutdown

  initial do { logTransition } enter Idle

  state Idle {
    on tempReading enter IdleCold
    on shutdown enter Off
  }

  choice IdleCold {
    if tooCold do { startHeating, logTransition } enter Heating \
    else enter IdleHot
  }

  choice IdleHot {
    if tooHot do { startCooling, logTransition } enter Cooling \
    else enter Idle
  }

  state Heating {
    entry do { startHeating }
    on tempReading enter HeatingNext
    on shutdown do { stopHvac } enter Off
  }

  choice HeatingNext {
    if tooHot do { stopHvac, startCooling, logTransition } enter Cooling \
    else do { stopHvac, logTransition } enter Idle
  }

  state Cooling {
    entry do { startCooling }
    on tempReading enter CoolingNext
    on shutdown do { stopHvac } enter Off
  }

  choice CoolingNext {
    if tooCold do { stopHvac, startHeating, logTransition } enter Heating \
    else do { stopHvac, logTransition } enter Idle
  }

  state Off
}
