FPP specification, section 5.14: Topology Definitions
=====================================================

Empty topology

  $ cat > t.fpp <<EOF
  > topology Empty { }
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 5.14 Component instance specifiers (Section 7.2)

  $ cat > t.fpp <<EOF
  > passive component A { }
  > passive component B { }
  > passive component C { }
  > instance a: A base id 0x100
  > instance b: B base id 0x200
  > instance c: C base id 0x300
  > topology T {
  >   instance a
  >   instance b
  >   instance c
  > }
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 5.14 Direct connection graph (Section 7.3)

  $ cat > t.fpp <<EOF
  > passive component Src { output port p1: serial }
  > passive component Dst { sync input port p: serial }
  > instance a: Src base id 0x100
  > instance c: Dst base id 0x200
  > instance d: Dst base id 0x300
  > topology T {
  >   instance a
  >   instance c
  >   instance d
  >   connections C1 { a.p1 -> c.p }
  >   connections C1 { a.p1 -> d.p }
  > }
  > EOF
  $ ofpp check t.fpp
  ✗ t.fpp:1:25: error in SM '<tu>.T': too many connections on output port a.p1 (2 connections, port size 1)
  
  ✗ 1/1 file failed
  [1]

Section 5.14 Indexed connections

  $ cat > t.fpp <<EOF
  > passive component Src { output port p1: [4] serial }
  > passive component Dst { sync input port p: serial }
  > instance a: Src base id 0x100
  > instance c: Dst base id 0x200
  > instance d: Dst base id 0x300
  > topology T {
  >   instance a
  >   instance c
  >   instance d
  >   connections C1 {
  >     a.p1[0] -> c.p
  >     a.p1[1] -> d.p
  >   }
  > }
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 5.14 Unmatched connections

  $ cat > t.fpp <<EOF
  > port Ping
  > passive component A {
  >   output port out: Ping
  >   sync input port pingIn: Ping
  >   match pingIn with out
  > }
  > passive component B { sync input port dataIn: Ping }
  > instance a: A base id 0x100
  > instance b: B base id 0x200
  > topology T {
  >   instance a
  >   instance b
  >   connections Data { unmatched a.out -> b.dataIn }
  > }
  > EOF
  $ ofpp check t.fpp
  ! t.fpp:11:12: warning in SM '<tu>.T': port 'a.pingIn' is not connected
  ✓ t.fpp

Section 5.14 Topology import: from spec Section 7.12 example

  $ cat > t.fpp <<EOF
  > passive component CompA {
  >   output port p1: [4] serial
  >   output port p2: serial
  >   output port p3: serial
  > }
  > passive component CompB { output port p: serial }
  > passive component CompC { sync input port p: serial }
  > instance a: CompA base id 0x100
  > instance b: CompB base id 0x200
  > instance c: CompC base id 0x300
  > instance d: CompC base id 0x400
  > instance e: CompC base id 0x500
  > instance f: CompC base id 0x600
  > topology A {
  >   instance a
  >   instance b
  >   instance c
  >   connections C1 { a.p1 -> c.p }
  >   connections C2 { b.p -> c.p }
  > }
  > topology B {
  >   import A
  >   instance d
  >   instance e
  >   instance f
  >   connections C1 { a.p1 -> d.p }
  >   connections C2 { a.p2 -> e.p }
  >   connections C3 { a.p3 -> f.p }
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+--------+------------------------------+
  |   | Location    | SM     | Warning                      |
  +---+-------------+--------+------------------------------+
  | ! | t.fpp:15:12 | <tu>.A | port 'a.p2' is not connected |
  | ! | t.fpp:15:12 | <tu>.A | port 'a.p3' is not connected |
  +---+-------------+--------+------------------------------+
  ✓ t.fpp

Section 5.14 Pattern graph: command connections (Section 7.3)

  $ cat > t.fpp <<EOF
  > module Fw {
  >   port Cmd
  >   port CmdResponse
  >   port CmdReg
  > }
  > passive component CommandDispatcher {
  >   output port cmdOut: [20] Fw.Cmd
  >   sync input port cmdRegIn: [20] Fw.CmdReg
  >   sync input port cmdRespIn: Fw.CmdResponse
  > }
  > active component CommandSequencer {
  >   async input port cmdIn: serial
  >   command recv port cmdRecv
  >   command resp port cmdResp
  >   command reg port cmdReg
  > }
  > active component EventLogger {
  >   async input port cmdIn: serial
  >   command recv port cmdRecv
  >   command resp port cmdResp
  >   command reg port cmdReg
  > }
  > instance commandDispatcher: CommandDispatcher base id 0x100
  > instance commandSequencer: CommandSequencer base id 0x200 \
  >   queue size 10
  > instance eventLogger: EventLogger base id 0x300 \
  >   queue size 10
  > topology T {
  >   instance commandDispatcher
  >   instance commandSequencer
  >   instance eventLogger
  >   command connections instance commandDispatcher
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+--------+------------------------------------------------+
  |   | Location    | SM     | Warning                                        |
  +---+-------------+--------+------------------------------------------------+
  | ! | t.fpp:28:12 | <tu>.T | port 'commandSequencer.cmdIn' is not connected |
  | ! | t.fpp:29:12 | <tu>.T | port 'eventLogger.cmdIn' is not connected      |
  +---+-------------+--------+------------------------------------------------+
  ✓ t.fpp

Section 5.14 Pattern graph: event connections (Section 7.3)

  $ cat > t.fpp <<EOF
  > module Fw { port Log; port LogText; port Time }
  > passive component EventLogger {
  >   sync input port logIn: Fw.Log
  > }
  > active component Sensor {
  >   async input port cmdIn: serial
  >   event port eventOut
  >   text event port textEventOut
  >   time get port timeGet
  >   event Overtemp severity warning high format "overtemp"
  > }
  > instance eventLogger: EventLogger base id 0x100
  > instance sensor: Sensor base id 0x200 queue size 10
  > topology T {
  >   instance eventLogger
  >   instance sensor
  >   event connections instance eventLogger
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+--------+---------------------------------------------+
  |   | Location    | SM     | Warning                                     |
  +---+-------------+--------+---------------------------------------------+
  | ! | t.fpp:16:12 | <tu>.T | port 'sensor.cmdIn' is not connected        |
  | ! | t.fpp:16:12 | <tu>.T | port 'sensor.textEventOut' is not connected |
  | ! | t.fpp:16:12 | <tu>.T | port 'sensor.timeGet' is not connected      |
  +---+-------------+--------+---------------------------------------------+
  ✓ t.fpp

Section 5.14 Pattern graph: health connections (Section 7.3)

  $ cat > t.fpp <<EOF
  > module Svc { port Ping }
  > active component HealthMonitor {
  >   async input port pingIn: [10] Svc.Ping
  >   output port pingOut: [10] Svc.Ping
  > }
  > active component Sensor {
  >   async input port pingIn: Svc.Ping
  >   output port pingOut: Svc.Ping
  > }
  > instance hlth: HealthMonitor base id 0x100 queue size 10
  > instance sensor: Sensor base id 0x200 queue size 10
  > topology T {
  >   instance hlth
  >   instance sensor
  >   health connections instance hlth
  > }
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 5.14 Pattern graph: param connections (Section 7.3)

  $ cat > t.fpp <<EOF
  > module Fw {
  >   port Cmd; port CmdResponse; port CmdReg
  >   port PrmGet; port PrmSet
  > }
  > passive component ParamDb {
  >   output port prmGetOut: Fw.PrmGet
  >   sync input port prmSetIn: Fw.PrmSet
  > }
  > active component Sensor {
  >   async input port cmdIn: serial
  >   param get port prmGet
  >   param set port prmSet
  >   command recv port cmdRecv
  >   command resp port cmdResp
  >   command reg port cmdReg
  >   param Threshold: F64 default 1.5
  > }
  > instance paramDb: ParamDb base id 0x100
  > instance sensor: Sensor base id 0x200 queue size 10
  > topology T {
  >   instance paramDb
  >   instance sensor
  >   param connections instance paramDb
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+--------+-------------------------------------------+
  |   | Location    | SM     | Warning                                   |
  +---+-------------+--------+-------------------------------------------+
  | ! | t.fpp:21:12 | <tu>.T | port 'paramDb.prmGetOut' is not connected |
  | ! | t.fpp:22:12 | <tu>.T | port 'sensor.cmdIn' is not connected      |
  | ! | t.fpp:22:12 | <tu>.T | port 'sensor.cmdRecv' is not connected    |
  | ! | t.fpp:22:12 | <tu>.T | port 'sensor.cmdReg' is not connected     |
  | ! | t.fpp:22:12 | <tu>.T | port 'sensor.cmdResp' is not connected    |
  | ! | t.fpp:22:12 | <tu>.T | port 'sensor.prmGet' is not connected     |
  +---+-------------+--------+-------------------------------------------+
  ✗ t.fpp:23:30: error in SM '<tu>.T': param pattern source has no Fw.PrmGet input port
  
  ✗ 1/1 file failed
  [1]

Section 5.14 Pattern graph: telemetry connections (Section 7.3)

  $ cat > t.fpp <<EOF
  > module Fw { port Tlm; port Time }
  > passive component TelemetryDb {
  >   sync input port tlmIn: Fw.Tlm
  > }
  > active component Sensor {
  >   async input port cmdIn: serial
  >   telemetry port tlmOut
  >   time get port timeGet
  >   telemetry Temperature: F64
  > }
  > instance telemetryDatabase: TelemetryDb base id 0x100
  > instance sensor: Sensor base id 0x200 queue size 10
  > topology T {
  >   instance telemetryDatabase
  >   instance sensor
  >   telemetry connections instance telemetryDatabase
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+--------+----------------------------------------+
  |   | Location    | SM     | Warning                                |
  +---+-------------+--------+----------------------------------------+
  | ! | t.fpp:15:12 | <tu>.T | port 'sensor.cmdIn' is not connected   |
  | ! | t.fpp:15:12 | <tu>.T | port 'sensor.timeGet' is not connected |
  +---+-------------+--------+----------------------------------------+
  ✓ t.fpp

Section 5.14 Pattern graph: text event connections (Section 7.3)

  $ cat > t.fpp <<EOF
  > module Fw { port LogText }
  > passive component TextLogger {
  >   sync input port textIn: Fw.LogText
  > }
  > active component Sensor {
  >   async input port cmdIn: serial
  >   text event port textEventOut
  > }
  > instance textLogger: TextLogger base id 0x100
  > instance sensor: Sensor base id 0x200 queue size 10
  > topology T {
  >   instance textLogger
  >   instance sensor
  >   text event connections instance textLogger
  > }
  > EOF
  $ ofpp check t.fpp
  ! t.fpp:13:12: warning in SM '<tu>.T': port 'sensor.cmdIn' is not connected
  ✓ t.fpp

Section 5.14 Pattern graph: time connections (Section 7.3)

  $ cat > t.fpp <<EOF
  > module Fw { port Time }
  > passive component TimeSource {
  >   output port timeOut: Fw.Time
  > }
  > active component Sensor {
  >   async input port cmdIn: serial
  >   time get port timeGet
  > }
  > instance timeSource: TimeSource base id 0x100
  > instance sensor: Sensor base id 0x200 queue size 10
  > topology T {
  >   instance timeSource
  >   instance sensor
  >   time connections instance timeSource
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+--------+--------------------------------------------+
  |   | Location    | SM     | Warning                                    |
  +---+-------------+--------+--------------------------------------------+
  | ! | t.fpp:13:12 | <tu>.T | port 'sensor.cmdIn' is not connected       |
  | ! | t.fpp:13:12 | <tu>.T | port 'sensor.timeGet' is not connected     |
  | ! | t.fpp:12:12 | <tu>.T | port 'timeSource.timeOut' is not connected |
  +---+-------------+--------+--------------------------------------------+
  ✗ t.fpp:14:29: error in SM '<tu>.T': time pattern source has no Fw.Time input port
  
  ✗ 1/1 file failed
  [1]

Section 5.14 Pattern graph with explicit target list (Section 7.3)

  $ cat > t.fpp <<EOF
  > module Fw { port Time }
  > passive component TimeSource {
  >   output port timeOut: [10] Fw.Time
  > }
  > active component SensorA {
  >   async input port cmdIn: serial
  >   time get port timeGet
  > }
  > active component SensorB {
  >   async input port cmdIn: serial
  >   time get port timeGet
  > }
  > instance timeSource: TimeSource base id 0x100
  > instance sensorA: SensorA base id 0x200 queue size 10
  > instance sensorB: SensorB base id 0x300 queue size 10
  > topology T {
  >   instance timeSource
  >   instance sensorA
  >   instance sensorB
  >   time connections instance timeSource { sensorA, sensorB }
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+--------+--------------------------------------------+
  |   | Location    | SM     | Warning                                    |
  +---+-------------+--------+--------------------------------------------+
  | ! | t.fpp:18:12 | <tu>.T | port 'sensorA.cmdIn' is not connected      |
  | ! | t.fpp:18:12 | <tu>.T | port 'sensorA.timeGet' is not connected    |
  | ! | t.fpp:19:12 | <tu>.T | port 'sensorB.cmdIn' is not connected      |
  | ! | t.fpp:19:12 | <tu>.T | port 'sensorB.timeGet' is not connected    |
  | ! | t.fpp:17:12 | <tu>.T | port 'timeSource.timeOut' is not connected |
  +---+-------------+--------+--------------------------------------------+
  ✗ t.fpp:20:29: error in SM '<tu>.T': time pattern source has no Fw.Time input port
  
  ✗ 1/1 file failed
  [1]

Section 5.14 CDH topology: from spec Example 1 (abbreviated)

  $ cat > t.fpp <<EOF
  > module Fw {
  >   port Cmd; port CmdResponse; port CmdReg
  >   port Log; port LogText; port Time; port Tlm
  > }
  > passive component CommandDispatcher {
  >   output port cmdOut: [20] Fw.Cmd
  >   sync input port cmdRegIn: [20] Fw.CmdReg
  >   sync input port cmdRespIn: Fw.CmdResponse
  >   sync input port comCmdIn: [10] serial
  > }
  > active component CommandSequencer {
  >   async input port cmdIn: serial
  >   output port comCmdOut: serial
  >   command recv port cmdRecv
  >   command resp port cmdResp
  >   command reg port cmdReg
  >   event port eventOut
  >   text event port textEventOut
  >   telemetry port tlmOut
  >   time get port timeGet
  > }
  > passive component EventLogger {
  >   sync input port logIn: Fw.Log
  >   output port comOut: serial
  > }
  > passive component TimeSource {
  >   output port timeOut: Fw.Time
  > }
  > passive component SocketGround {
  >   sync input port comEventIn: serial
  >   sync input port comTlmIn: serial
  >   output port comCmdOut: serial
  > }
  > instance commandDispatcher: CommandDispatcher base id 0x100
  > instance commandSequencer: CommandSequencer base id 0x200 \
  >   queue size 10
  > instance eventLogger: EventLogger base id 0x300
  > instance timeSource: TimeSource base id 0x400
  > instance socketGroundInterface: SocketGround base id 0x500
  > topology CDH {
  >   instance commandDispatcher
  >   instance commandSequencer
  >   instance eventLogger
  >   instance timeSource
  >   instance socketGroundInterface
  >   command connections instance commandDispatcher
  >   event connections instance eventLogger
  >   time connections instance timeSource
  >   connections CommandSequences {
  >     commandSequencer.comCmdOut -> commandDispatcher.comCmdIn
  >   }
  >   connections Downlink {
  >     eventLogger.comOut -> socketGroundInterface.comEventIn
  >   }
  >   connections Uplink {
  >     socketGroundInterface.comCmdOut -> commandDispatcher.comCmdIn
  >   }
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+----------+-----------------------------------------------+
  |   | Location    | SM       | Warning                                       |
  +---+-------------+----------+-----------------------------------------------+
  | ! | t.fpp:41:12 | <tu>.CDH | port 'commandSequencer.cmdIn' is not          |
  |   |             |          | connected                                     |
  | ! | t.fpp:41:12 | <tu>.CDH | port 'commandSequencer.textEventOut' is not   |
  |   |             |          | connected                                     |
  | ! | t.fpp:41:12 | <tu>.CDH | port 'commandSequencer.timeGet' is not        |
  |   |             |          | connected                                     |
  | ! | t.fpp:41:12 | <tu>.CDH | port 'commandSequencer.tlmOut' is not         |
  |   |             |          | connected                                     |
  | ! | t.fpp:44:12 | <tu>.CDH | port 'socketGroundInterface.comTlmIn' is not  |
  |   |             |          | connected                                     |
  | ! | t.fpp:43:12 | <tu>.CDH | port 'timeSource.timeOut' is not connected    |
  +---+-------------+----------+-----------------------------------------------+
  ✗ t.fpp:47:29: error in SM '<tu>.CDH': time pattern source has no Fw.Time input port
  
  ✗ 1/1 file failed
  [1]

Section 5.14 Topology import: from spec Example 2

  $ cat > t.fpp <<EOF
  > passive component A { }
  > passive component B { }
  > instance a: A base id 0x100
  > instance b: B base id 0x200
  > topology Sub { instance a; instance b }
  > topology Main { import Sub; instance a }
  > EOF
  $ ofpp check t.fpp
  ✓ t.fpp

Section 5.14 Telemetry packet sets: from spec Section 7.15 example

  $ cat > t.fpp <<EOF
  > module Fw { port Tlm; port Time }
  > active component CommandDispatcher {
  >   async input port cmdIn: serial
  >   telemetry port tlmOut
  >   time get port timeGet
  >   telemetry commandsDispatched: U32
  > }
  > active component RateGroup {
  >   async input port cycleIn: serial
  >   telemetry port tlmOut
  >   time get port timeGet
  >   telemetry rgMaxTime: U32
  > }
  > active component Adcs {
  >   async input port cmdIn: serial
  >   telemetry port tlmOut
  >   time get port timeGet
  >   telemetry mode: U32
  >   telemetry attitude: F64
  >   telemetry extraTelemetry: U32
  > }
  > instance commandDispatcher: CommandDispatcher base id 0x100 \
  >   queue size 10
  > instance rateGroup1Hz: RateGroup base id 0x200 queue size 10
  > instance adcs: Adcs base id 0x300 queue size 10
  > deployment topology T {
  >   instance commandDispatcher
  >   instance rateGroup1Hz
  >   instance adcs
  >   telemetry packets Packets {
  >     packet CDH id 0 group 0 {
  >       commandDispatcher.commandsDispatched
  >       rateGroup1Hz.rgMaxTime
  >     }
  >     packet ADCS id 1 group 2 {
  >       adcs.mode
  >       adcs.attitude
  >     }
  >   } omit {
  >     adcs.extraTelemetry
  >   }
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+--------+-------------------------------------------------+
  |   | Location    | SM     | Warning                                         |
  +---+-------------+--------+-------------------------------------------------+
  | ! | t.fpp:28:12 | <tu>.T | port 'adcs.cmdIn' is not connected              |
  | ! | t.fpp:28:12 | <tu>.T | port 'adcs.timeGet' is not connected            |
  | ! | t.fpp:28:12 | <tu>.T | port 'adcs.tlmOut' is not connected             |
  | ! | t.fpp:26:12 | <tu>.T | port 'commandDispatcher.cmdIn' is not connected |
  | ! | t.fpp:26:12 | <tu>.T | port 'commandDispatcher.timeGet' is not         |
  |   |             |        | connected                                       |
  | ! | t.fpp:26:12 | <tu>.T | port 'commandDispatcher.tlmOut' is not          |
  |   |             |        | connected                                       |
  | ! | t.fpp:27:12 | <tu>.T | port 'rateGroup1Hz.cycleIn' is not connected    |
  | ! | t.fpp:27:12 | <tu>.T | port 'rateGroup1Hz.timeGet' is not connected    |
  | ! | t.fpp:27:12 | <tu>.T | port 'rateGroup1Hz.tlmOut' is not connected     |
  +---+-------------+--------+-------------------------------------------------+
  ✓ t.fpp

Section 5.14 Telemetry packet: group is required, id is optional

  $ cat > t.fpp <<EOF
  > module Fw { port Tlm; port Time }
  > active component S {
  >   async input port cmdIn: serial
  >   telemetry port tlmOut
  >   time get port timeGet
  >   telemetry A: U32
  > }
  > instance s: S base id 0x100 queue size 10
  > deployment topology T {
  >   instance s
  >   telemetry packets Pkts {
  >     packet P group 0 { s.A }
  >   }
  > }
  > EOF
  $ ofpp check t.fpp
  +---+-------------+--------+-----------------------------------+
  |   | Location    | SM     | Warning                           |
  +---+-------------+--------+-----------------------------------+
  | ! | t.fpp:10:12 | <tu>.T | port 's.cmdIn' is not connected   |
  | ! | t.fpp:10:12 | <tu>.T | port 's.timeGet' is not connected |
  | ! | t.fpp:10:12 | <tu>.T | port 's.tlmOut' is not connected  |
  +---+-------------+--------+-----------------------------------+
  ✓ t.fpp

Section 5.14 Instance param overrides: native FPP per-topology configuration

  $ cat > t.fpp <<'EOF'
  > port BlockConnect(name: string)
  > passive component Block {
  >   sync input port connect: BlockConnect
  > }
  > instance blk: Block base id 0
  > topology T1 {
  >   instance blk(name = "disk-a")
  > }
  > topology T2 {
  >   instance blk(name = "disk-b")
  > }
  > type FwSizeStoreType = U16
  > constant FW_FIXED_LENGTH_STRING_SIZE = 80
  > EOF
  $ ofpp check t.fpp
  +---+-------------+---------+-------------------------------------+
  |   | Location    | SM      | Warning                             |
  +---+-------------+---------+-------------------------------------+
  | ! | t.fpp:7:12  | <tu>.T1 | port 'blk.connect' is not connected |
  | ! | t.fpp:10:12 | <tu>.T2 | port 'blk.connect' is not connected |
  +---+-------------+---------+-------------------------------------+
  ✓ t.fpp


Section 5.14 Instance param overrides: multiple params with mixed types

  $ cat > t.fpp <<'EOF'
  > port NetConnect(ipv4Only: bool, ipv6Only: bool, _0: string)
  > passive component Net {
  >   sync input port connect: NetConnect
  > }
  > instance net: Net base id 0
  > topology T {
  >   instance net(ipv4Only = false, ipv6Only = true, _0 = "tap0")
  > }
  > type FwSizeStoreType = U16
  > constant FW_FIXED_LENGTH_STRING_SIZE = 80
  > EOF
  $ ofpp check t.fpp
  ! t.fpp:7:12: warning in SM '<tu>.T': port 'net.connect' is not connected
  ✓ t.fpp

Section 5.14 Telemetry packet: missing group is a syntax error

  $ cat > t.fpp <<EOF
  > module Fw { port Tlm; port Time }
  > active component S {
  >   async input port cmdIn: serial
  >   telemetry port tlmOut
  >   time get port timeGet
  >   telemetry A: U32
  > }
  > instance s: S base id 0x100 queue size 10
  > deployment topology T {
  >   instance s
  >   telemetry packets Pkts {
  >     packet P { s.A }
  >   }
  > }
  > EOF
  $ ofpp check t.fpp
  ✗ t.fpp:12:14: syntax error
  
  ✗ 1/1 file failed
  [1]

