open! Import
open! Signal

let ( <--. ) dst src = dst := Bits.of_int_trunc ~width:(Bits.width !dst) src

let assign_reg dst src =
  Cyclesim.Reg.of_bits dst (Bits.of_int_trunc ~width:(Cyclesim.Reg.width_in_bits dst) src)
;;

let%expect_test "Cyclesim.internal_port can peek at combinational node" =
  let create_sim () =
    let acc, a, b = input "acc" 8, input "a" 8, input "b" 8 in
    let foo = uresize (a *: b) ~width:8 -- "foo" in
    let summed = acc +: foo -- "summed" in
    let c = output "c" summed in
    Circuit.create_exn ~name:"sim" [ c ]
    |> Cyclesim.create ~config:Cyclesim.Config.trace_all
  in
  let sim = create_sim () in
  let acc = Cyclesim.in_port sim "acc" in
  let a = Cyclesim.in_port sim "a" in
  let b = Cyclesim.in_port sim "b" in
  acc <--. 10;
  a <--. 20;
  b <--. 3;
  Cyclesim.cycle sim;
  let summed =
    Cyclesim.lookup_node_by_name sim "summed" |> Option.value_exn |> Cyclesim.Node.to_int
  in
  let foo =
    Cyclesim.lookup_node_by_name sim "foo" |> Option.value_exn |> Cyclesim.Node.to_int
  in
  Stdio.print_endline [%string "Foo = %{foo#Int}"];
  Stdio.print_endline [%string "Summed = %{summed#Int}"];
  [%expect
    {|
    Foo = 60
    Summed = 70
    |}]
;;

let%expect_test "lookup_reg can peek and poke internal registers" =
  let create_sim () =
    let clock = input "clock" 1 in
    let x = input "x" 8 in
    let x1 = Signal.reg (Reg_spec.create ~clock ()) x -- "x1" in
    let x2 = Signal.reg (Reg_spec.create ~clock ()) x1 -- "x2" in
    Circuit.create_exn ~name:"sim" [ output "y" x2 ]
    |> Cyclesim.create ~config:Cyclesim.Config.trace_all
  in
  let sim = create_sim () in
  let x = Cyclesim.in_port sim "x" in
  let x1 = Option.value_exn (Cyclesim.lookup_reg_by_name sim "x1") in
  let x2 = Option.value_exn (Cyclesim.lookup_reg_by_name sim "x2") in
  Expect_test_helpers_base.require_does_raise (fun () ->
    Option.value_exn
      ~message:"Cannot lookup reg as memory"
      (Cyclesim.lookup_mem_by_name sim "x1"));
  [%expect {| "Cannot lookup reg as memory" |}];
  let print_internal () =
    printf "x1 = %d, x2 = %d\n" (Cyclesim.Reg.to_int x1) (Cyclesim.Reg.to_int x2)
  in
  x <--. 23;
  print_internal ();
  [%expect {| x1 = 0, x2 = 0 |}];
  Cyclesim.cycle sim;
  x <--. 0;
  print_internal ();
  [%expect {| x1 = 23, x2 = 0 |}];
  Cyclesim.cycle sim;
  print_internal ();
  [%expect {| x1 = 0, x2 = 23 |}];
  Cyclesim.cycle sim;
  print_internal ();
  [%expect {| x1 = 0, x2 = 0 |}];
  (* Replace the contents of a register with some dummy value and make sure it is picked
     up by the simulator.
  *)
  assign_reg x1 75;
  Cyclesim.cycle sim;
  print_internal ();
  [%expect {| x1 = 0, x2 = 75 |}]
;;

let assign_mem dst ~address src =
  Cyclesim.Memory.of_bits
    dst
    ~address
    (Bits.of_int_trunc ~width:(Cyclesim.Memory.width_in_bits dst) src)
;;

let%expect_test "lookup_mem can read and write internal memory" =
  let create_sim () =
    let read_address = input "read_address" 8 in
    let write_clock = input "clock" 1 in
    let write_address = input "write_address" 8 in
    let write_data = input "write_data" 8 in
    let write_enable = input "write_enable" 1 in
    let mem =
      Signal.multiport_memory
        256
        ~name:"bar"
        ~write_ports:[| { write_clock; write_data; write_enable; write_address } |]
        ~read_addresses:[| read_address |]
    in
    Circuit.create_exn ~name:"memory_circuit" [ output "read_data" mem.(0) ]
    |> Cyclesim.create ~config:Cyclesim.Config.trace_all
  in
  let sim = create_sim () in
  let read_address = Cyclesim.in_port sim "read_address" in
  let write_address = Cyclesim.in_port sim "write_address" in
  let write_data = Cyclesim.in_port sim "write_data" in
  let write_enable = Cyclesim.in_port sim "write_enable" in
  let read_data = Cyclesim.out_port sim "read_data" in
  (* Cannot lookup a memory as a reg. *)
  Expect_test_helpers_base.require_does_raise (fun () ->
    Option.value_exn
      ~message:"Cannot lookup memory as reg"
      (Cyclesim.lookup_reg_by_name sim "bar"));
  [%expect {| "Cannot lookup memory as reg" |}];
  let mem = Option.value_exn (Cyclesim.lookup_mem_by_name sim "bar") in
  (* Write mem.(17) normally, and make sure we can read it through [mem] *)
  write_address <--. 17;
  write_data <--. 19;
  write_enable <--. 1;
  Cyclesim.cycle sim;
  printf "peeking mem[17] value = %d" (Cyclesim.Memory.to_int ~address:17 mem);
  [%expect {| peeking mem[17] value = 19 |}];
  write_enable <--. 0;
  (* Poke mem.(42) with a value, and make sure the regular simulation reads out that value
     in the memory.
  *)
  assign_mem mem ~address:42 123;
  read_address <--. 42;
  Cyclesim.cycle sim;
  printf "Read_data = %d" (Bits.to_int_trunc !read_data);
  [%expect {| Read_data = 123 |}];
  (* Write a value via hardcaml, and make sure that the value is written after calling
     Cyclesim.cycle
  *)
  assign_mem mem ~address:24 49;
  printf "mem[24] directly after poke = %d" (Cyclesim.Memory.to_int mem ~address:24);
  [%expect {| mem[24] directly after poke = 49 |}];
  write_address <--. 24;
  write_data <--. 64;
  write_enable <--. 1;
  Cyclesim.cycle_before_clock_edge sim;
  printf "mem[24] before clock edge = %d" (Cyclesim.Memory.to_int mem ~address:24);
  [%expect {| mem[24] before clock edge = 49 |}];
  Cyclesim.cycle sim;
  printf "mem[24] after a full cycle = %d" (Cyclesim.Memory.to_int mem ~address:24);
  [%expect {| mem[24] after a full cycle = 64 |}]
;;

(* A register which is not enabled must hold a value written through [Cyclesim.Reg]. *)
let test_poke_register ~width =
  let clock = input "clock" 1 in
  let clear = input "clear" 1 in
  let enable = input "enable" 1 in
  let q = reg (Reg_spec.create ~clock ~clear ()) ~enable (input "d" width) -- "q" in
  let sim =
    Circuit.create_exn ~name:"sim" [ output "o" q ]
    |> Cyclesim.create ~config:Cyclesim.Config.trace_all
  in
  let q = Option.value_exn (Cyclesim.lookup_reg_by_name sim "q") in
  let o = Cyclesim.out_port sim "o" in
  let cycle ?(clear = 0) ?(enable = 0) name =
    Cyclesim.in_port sim "clear" <--. clear;
    Cyclesim.in_port sim "enable" <--. enable;
    Cyclesim.cycle sim;
    print_s [%message name ~q:(Cyclesim.Reg.to_bits q : Bits.t) ~o:(!o : Bits.t)]
  in
  let poke = Bits.concat_msb [ Bits.of_int_trunc ~width:4 9; Bits.ones (width - 4) ] in
  Cyclesim.in_port sim "d" := Bits.of_int_trunc ~width 5;
  Cyclesim.Reg.of_bits q poke;
  cycle "disabled";
  cycle "disabled";
  cycle ~enable:1 "enabled";
  let poke_mutable = Bits.Mutable.create width in
  Bits.Mutable.copy_bits ~src:poke ~dst:poke_mutable;
  Cyclesim.Reg.of_bits_mutable q poke_mutable;
  cycle "disabled";
  cycle ~clear:1 "cleared";
  Cyclesim.Reg.of_int q 6;
  cycle "disabled"
;;

let%expect_test "writing a register which is not enabled" =
  test_poke_register ~width:8;
  [%expect
    {|
    (disabled
      (q 10011111)
      (o 10011111))
    (disabled
      (q 10011111)
      (o 10011111))
    (enabled
      (q 00000101)
      (o 00000101))
    (disabled
      (q 10011111)
      (o 10011111))
    (cleared
      (q 00000000)
      (o 00000000))
    (disabled
      (q 00000110)
      (o 00000110))
    |}];
  (* More than 1 word. *)
  test_poke_register ~width:68;
  [%expect
    {|
    (disabled
      (q 10011111111111111111111111111111111111111111111111111111111111111111)
      (o 10011111111111111111111111111111111111111111111111111111111111111111))
    (disabled
      (q 10011111111111111111111111111111111111111111111111111111111111111111)
      (o 10011111111111111111111111111111111111111111111111111111111111111111))
    (enabled
      (q 00000000000000000000000000000000000000000000000000000000000000000101)
      (o 00000000000000000000000000000000000000000000000000000000000000000101))
    (disabled
      (q 10011111111111111111111111111111111111111111111111111111111111111111)
      (o 10011111111111111111111111111111111111111111111111111111111111111111))
    (cleared
      (q 00000000000000000000000000000000000000000000000000000000000000000000)
      (o 00000000000000000000000000000000000000000000000000000000000000000000))
    (disabled
      (q 00000000000000000000000000000000000000000000000000000000000000000110)
      (o 00000000000000000000000000000000000000000000000000000000000000000110))
    |}]
;;

let%expect_test "writing registers which are not enabled in multiple clock domains" =
  (* The registers have different widths, and are in domains which do not tick together. *)
  let reg_in_domain name ~width =
    let clock = input ("clock_" ^ name) 1 in
    let d = input ("d_" ^ name) width in
    reg (Reg_spec.create ~clock ()) ~enable:(input ("enable_" ^ name) 1) d -- ("q_" ^ name)
  in
  let a = reg_in_domain "a" ~width:8 in
  let b = reg_in_domain "b" ~width:68 in
  let c = reg_in_domain "c" ~width:16 in
  let sim =
    Circuit.create_exn ~name:"sim" [ output "o_a" a; output "o_b" b; output "o_c" c ]
    |> Cyclesim.create
         ~config:
           { Cyclesim.Config.trace_all with
             clock_mode =
               By_input_clocks
                 (Cyclesim_clock_domain.create_list
                    [ "clock_a", 1; "clock_b", 2; "clock_c", 3 ])
           }
  in
  let regs =
    List.map [ "q_a"; "q_b"; "q_c" ] ~f:(fun name ->
      Option.value_exn (Cyclesim.lookup_reg_by_name sim name))
  in
  List.iteri regs ~f:(fun i reg -> Cyclesim.Reg.of_int reg (i + 75));
  let print () = print_s [%sexp (List.map regs ~f:Cyclesim.Reg.to_int : int list)] in
  print ();
  [%expect {| (75 76 77) |}];
  for _ = 1 to 6 do
    Cyclesim.cycle sim
  done;
  print ();
  [%expect {| (75 76 77) |}];
  Cyclesim.in_port sim "enable_b" <--. 1;
  for _ = 1 to 6 do
    Cyclesim.cycle sim
  done;
  print ();
  [%expect {| (75 0 77) |}]
;;
