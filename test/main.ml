open OUnit2

let tests =
  "WolfCaml"
  >::: [
         Test_tokenizer.tests;
         Test_parser.tests;
         Test_memory.tests;
         Test_resolver.tests;
         Test_evaluation.tests;
         Test_point_generator.tests;
         Test_locked_functions.tests;
         Test_pretty_print.tests
       ]

let _ = run_test_tt_main tests
