End-to-end tests for the fixparse command line. Run with `dune test`; after an
intended output change, accept the new output with `dune promote`.

A small log: logon, a limit buy, an ack, a full fill, then a fill that
overfills the order. The last line has a hand-edited checksum.

  $ cat > session.fix <<'LOG'
  > # comments and blank lines are skipped
  > 
  > 8=FIX.4.4|9=42|35=A|49=CLIENT|56=BROKER|34=1|98=0|108=30|10=172|
  > 8=FIX.4.4|9=74|35=D|49=CLIENT|56=BROKER|34=2|11=ORD-1|55=AAPL|54=1|38=100|40=2|44=187.25|10=006|
  > 8=FIX.4.4|9=94|35=8|49=BROKER|56=CLIENT|34=1|37=B-1|11=ORD-1|17=E-1|150=0|39=0|55=AAPL|54=1|151=100|14=0|6=0|10=094|
  > 8=FIX.4.4|9=116|35=8|49=BROKER|56=CLIENT|34=2|37=B-1|11=ORD-1|17=E-2|150=F|39=2|55=AAPL|54=1|32=100|31=187.20|151=0|14=100|6=187.20|10=169|
  > 8=FIX.4.4|9=115|35=8|49=BROKER|56=CLIENT|34=3|37=B-1|11=ORD-1|17=E-3|150=F|39=2|55=AAPL|54=1|32=10|31=187.20|151=0|14=110|6=187.20|10=123|
  > 8=FIX.4.4|9=42|35=A|49=CLIENT|56=BROKER|34=1|98=0|108=30|10=000|
  > LOG

By default every message is explained, and the bad checksum fails the run:

  $ fixparse session.fix
  line 3  Logon (35=A)  FIX.4.4  seq 1  CLIENT -> BROKER
      EncryptMethod  0
      HeartBtInt     30s
      Verified       body 42 bytes, checksum 172
  
  line 4  NewOrderSingle (35=D)  FIX.4.4  seq 2  CLIENT -> BROKER
      ClOrdID        ORD-1
      Order          Buy 100 AAPL
      Type           Limit @ 187.25
      Verified       body 74 bytes, checksum 006
  
  line 5  ExecutionReport (35=8)  FIX.4.4  seq 1  BROKER -> CLIENT
      OrderID        B-1
      ExecID         E-1
      Event          New -> New
      Order          Buy AAPL
      Filled         0 @ avg 0, 100 left
      Verified       body 94 bytes, checksum 094
  
  line 6  ExecutionReport (35=8)  FIX.4.4  seq 2  BROKER -> CLIENT
      OrderID        B-1
      ExecID         E-2
      Event          Trade -> Filled
      Order          Buy AAPL
      This fill      100 @ 187.20
      Filled         100 @ avg 187.20, 0 left
      Verified       body 116 bytes, checksum 169
  
  line 7  ExecutionReport (35=8)  FIX.4.4  seq 3  BROKER -> CLIENT
      OrderID        B-1
      ExecID         E-3
      Event          Trade -> Filled
      Order          Buy AAPL
      This fill      10 @ 187.20
      Filled         110 @ avg 187.20, 0 left
      Verified       body 115 bytes, checksum 123
  
  line 8  INVALID: CheckSum says 000 but the message sums to 172
  
  [1]

Messages can also come from stdin, and be filtered by type (code or name):

  $ fixparse --type D,logon < session.fix
  line 3  Logon (35=A)  FIX.4.4  seq 1  CLIENT -> BROKER
      EncryptMethod  0
      HeartBtInt     30s
      Verified       body 42 bytes, checksum 172
  
  line 4  NewOrderSingle (35=D)  FIX.4.4  seq 2  CLIENT -> BROKER
      ClOrdID        ORD-1
      Order          Buy 100 AAPL
      Type           Limit @ 187.25
      Verified       body 74 bytes, checksum 006
  
  line 8  INVALID: CheckSum says 000 but the message sums to 172
  
  [1]

JSON output, one object per line:

  $ fixparse --json --type D session.fix
  {"line":4,"valid":true,"msg_type":"D","name":"NewOrderSingle","begin_string":"FIX.4.4","sender":"CLIENT","target":"BROKER","seq":2,"sending_time":null,"summary":{"ClOrdID":"ORD-1","Order":"Buy 100 AAPL","Type":"Limit @ 187.25"},"fields":[{"tag":49,"name":"SenderCompID","value":"CLIENT"},{"tag":56,"name":"TargetCompID","value":"BROKER"},{"tag":34,"name":"MsgSeqNum","value":"2"},{"tag":11,"name":"ClOrdID","value":"ORD-1"},{"tag":55,"name":"Symbol","value":"AAPL"},{"tag":54,"name":"Side","value":"1"},{"tag":38,"name":"OrderQty","value":"100"},{"tag":40,"name":"OrdType","value":"2"},{"tag":44,"name":"Price","value":"187.25"}]}
  {"line":8,"valid":false,"error":"CheckSum says 000 but the message sums to 172"}
  [1]

Counts:

  $ fixparse --stats session.fix
  line 8  INVALID: CheckSum says 000 but the message sums to 172
  
  Messages    5 valid, 1 invalid
  By type     ExecutionReport 3, Logon 1, NewOrderSingle 1
  By symbol   AAPL 4
  By side     Buy 4
  By sender   BROKER 3, CLIENT 2
  [1]

The order tracker spots the overfill, and fails the run because of it:

  $ fixparse --orders --type 8 session.fix
  line 8  INVALID: CheckSum says 000 but the message sums to 172
  
  Orders (1)
    ORD-1                  Buy 100 AAPL @ 187.25      Filled           110 filled @ avg 187.20 in 2 fills
  
  Problems (2)
    BROKER #3      ORD-1      fill received after the order was Filled
    BROKER #3      ORD-1      overfilled: 110 filled on an order for 100
  [1]

A file that doesn't exist:

  $ fixparse missing.fix
  fixparse: missing.fix: No such file or directory
  [1]
