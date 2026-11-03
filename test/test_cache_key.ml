open Core

let cache_key
  ?(verilog_contents = "module top; endmodule")
  ?(verilator_args = [ "--no-timing" ])
  files
  =
  Hardcaml_verilator.For_testing.compilation_cache_key
    ~verilog_contents
    ~verilator_args
    ~extra_verilog_files:files
;;

let%expect_test "cache external Verilog by ordered contents, not paths" =
  let first_dir = Filename_unix.temp_dir "verilator-cache-first" "" in
  let second_dir = Filename_unix.temp_dir "verilator-cache-second" "" in
  let first = first_dir ^/ "first.v" in
  let second = second_dir ^/ "second.v" in
  Out_channel.write_all first ~data:"module external; endmodule\n";
  Out_channel.write_all second ~data:"module external; endmodule\n";
  printf "same contents: %b\n" (String.equal (cache_key [ first ]) (cache_key [ second ]));
  Out_channel.write_all second ~data:"module changed; endmodule\n";
  printf
    "changed contents: %b\n"
    (not (String.equal (cache_key [ first ]) (cache_key [ second ])));
  [%expect
    {|
    same contents: true
    changed contents: true
    |}]
;;

let%expect_test "cache-key sections and items are domain-separated" =
  let file = Filename_unix.temp_file "verilator-cache-key" ".v" in
  Out_channel.write_all file ~data:"x";
  let argument_key = cache_key ~verilog_contents:"" ~verilator_args:[ "x" ] [] in
  let file_key = cache_key ~verilog_contents:"" ~verilator_args:[] [ file ] in
  printf "argument versus file: %b\n" (not (String.equal argument_key file_key));
  let split_args = cache_key ~verilator_args:[ "x"; "y" ] [] in
  let joined_arg = cache_key ~verilator_args:[ "xy" ] [] in
  printf "split versus joined arguments: %b\n" (not (String.equal split_args joined_arg));
  [%expect
    {|
    argument versus file: true
    split versus joined arguments: true
    |}]
;;
