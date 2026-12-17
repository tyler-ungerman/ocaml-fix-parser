let () =
  Alcotest.run "fix_parser"
    [
      ("Decimal", Test_decimal.tests);
      ("Field", Test_field.tests);
      ("Message", Test_message.tests);
      ("Decode", Test_decode.tests);
      ("Group", Test_group.tests);
      ("Encode", Test_encode.tests);
      ("Framer", Test_framer.tests);
      ("Order_tracker", Test_order_tracker.tests);
      ("Session", Test_session.tests);
      ("Properties", Test_properties.tests);
    ]
