state machine Thermostat {
  action startHeating
  action startCooling
  action stopHvac

  guard tooHot
  guard tooCold

  signal tempReading
  signal shutdown

  initial enter Idle

  state Idle {
    on tempReading enter Check
    on shutdown enter Off
  }

  choice Check {
    if tooCold enter Heating \
    else enter CheckHot
  }

  choice CheckHot {
    if tooHot enter Cooling \
    else enter Idle
  }

  state Heating {
    entry do { startHeating }
    on tempReading do { stopHvac } enter Idle
    on shutdown do { stopHvac } enter Off
  }

  state Cooling {
    entry do { startCooling }
    on tempReading do { stopHvac } enter Idle
    on shutdown do { stopHvac } enter Off
  }

  state Off
}
