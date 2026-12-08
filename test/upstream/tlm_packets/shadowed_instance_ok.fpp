module Fw {

  port Time

  port Tlm

}

passive component C {

  time get port timeGetOut

  telemetry port tlmOut

  telemetry T: U32

}

instance c1: C base id 0x100

instance c2: C base id 0x200

instance c3: C base id 0x300

instance c4: C base id 0x400
module M {

  passive component C {

  }

  instance c1: C base id 0x500

  deployment topology T {

    instance .c1

    telemetry packets P {

      packet P1 group 0 {
        .c1.T
      }

    }

  }

}
