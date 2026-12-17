let () =
  Alcotest.run "fix_parser"
    [
      ("Decimal", Test_decimal.tests);
      ("Field", Test_field.tests);
      ("Message", Test_message.tests);
      ("Decode", Test_decode.tests);
      ("Encode", Test_encode.tests);
      ("Framer", Test_framer.tests);
      ("Properties", Test_properties.tests);
    ]
