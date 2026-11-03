open Core
open Hardcaml
module Ctypes = Ctypes [@@alert "-deprecated"]
open Ctypes
open Ctypes_foreign_flat
open Foreign
module Unix = Core_unix
module Optimization_level = Optimization_level
module Threads = Threads
module Output_split = Output_split
module Config = Config

module Cache = struct
  type t =
    | No_cache
    | Hashed of
        { cache_dir : string
        ; raise_if_not_found : bool
        }
    | Explicit of { file_name : string }
  [@@deriving sexp, bin_io]
end

module Simulation_backend = struct
  type t =
    | Hardcaml
    | Verilator of Cache.t
  [@@deriving sexp, bin_io]

  let verilator_flags =
    let open Core.Command.Let_syntax in
    [%map_open
      let cache_dir =
        flag
          "verilator-cache-dir"
          (optional string)
          ~doc:"<directory> Cache directory for verilator."
      and file_name =
        flag
          "verilator-file-name"
          (optional string)
          ~doc:"<filename> Explicit file name to use for the verilator shared library."
      in
      match cache_dir, file_name with
      | None, None -> Cache.No_cache
      | Some cache_dir, None -> Cache.Hashed { cache_dir; raise_if_not_found = false }
      | None, Some file_name -> Cache.Explicit { file_name }
      | Some _, Some _ ->
        raise_s
          [%message
            "only one of -verilator-cache-dir and -verilator-file-name may be specified"]]
  ;;

  let flag =
    let open Core.Command.Let_syntax in
    [%map_open
      let use_verilator = flag "verilator" no_arg ~doc:"<flag> Use the verilator backend"
      and cache = verilator_flags in
      if use_verilator
      then Verilator cache
      else (
        match cache with
        | No_cache -> Hardcaml
        | Hashed _ | Explicit _ ->
          raise_s
            [%message
              "-verilator-cache-dir and -verilator-file-name may only be specified along \
               with -verilator flag"])]
  ;;
end

let verilator_t : [ `verilator ] structure typ = structure "verilator"

type input_port = Bits.t -> unit
type output_port = unit -> Bits.t

type internal_getter =
  | Signal of
      { bits : Bits.Mutable.t
      ; update : unit -> unit
      }
  | Memory of { unsafe_get64 : address:int -> int -> int64 }

type internal_port =
  { signal : Signal.t
  ; getter : internal_getter
  ; aliases : string list
  }

type t =
  { input_setters : (string, input_port) List.Assoc.t
  ; output_getters : (string, output_port) List.Assoc.t
  ; internal_getters : (string, internal_port) List.Assoc.t
  ; eval : unit -> unit
  ; complete : unit -> unit
  }

type 'a with_options =
  ?cache:Cache.t
  -> ?build_dir:string
  -> ?verilator_config:Config.t
  -> ?config:Cyclesim.Config.t
  -> ?extra_verilog_files:string list
  -> ?verilator_args:string list
  -> 'a

let sprintf = Printf.sprintf
let init_name ~circuit_name = sprintf "hardcaml_verilator_%s_init" circuit_name
let complete_name ~circuit_name = sprintf "hardcaml_verilator_%s_final" circuit_name
let eval_name ~circuit_name = sprintf "hardcaml_verilator_%s_eval" circuit_name

(* This is obtained based on an empirical observation of verilator generated outputs. *)
let sanitize_port_name port_name =
  let port_name = String.substr_replace_all port_name ~pattern:"__" ~with_:"___05F" in
  String.concat_map port_name ~f:(fun c ->
    if Char.is_alphanum c || Char.equal c '_'
    then String.of_char c
    else sprintf "__%03X" (Char.to_int c))
;;

let input_addr_fn_name ~circuit_name ~port_name =
  sprintf "hardcaml_verilator_%s_%s_addr" circuit_name (sanitize_port_name port_name)
;;

let output_addr_fn_name ~circuit_name ~port_name =
  sprintf "hardcaml_verilator_%s_%s_addr" circuit_name (sanitize_port_name port_name)
;;

let internal_addr_fn_name ~circuit_name =
  sprintf "hardcaml_verilator_%s_internal_variable_lookup_addr" circuit_name
;;

let internal_signals circuit (config : Cyclesim.Config.t) =
  match config.is_internal_port with
  | None -> []
  | Some f ->
    let is_internal s =
      (not (Circuit.is_input circuit s))
      && (not (Circuit.is_output circuit s))
      && (not (Signal.is_empty s))
      && f s
    in
    Signal_graph.filter (Circuit.signal_graph circuit) ~f:is_internal
    |> List.filter_map ~f:(fun signal ->
      match Signal.names signal with
      | [] -> None (* only use named internal signals *)
      | names -> Some (signal, names))
;;

let internal_signals_with_verilog_names
  circuit
  (config : Cyclesim.Config.t)
  ~(verilog_name_by_id : Rtl.Ast.Signals_name_map.t)
  =
  internal_signals circuit config
  |> List.map ~f:(fun (signal, names) ->
    let uid = Signal.uid signal in
    let names =
      List.mapi names ~f:(fun idx _ ->
        let lookup = uid, idx in
        Map.find_exn verilog_name_by_id lookup)
    in
    signal, names)
;;

let[@inline always] ceil_div a b = if a % b = 0 then a / b else (a / b) + 1

(* If verbose is set, the output will be printed anyway, otherwise capture the output and
   display it on error. *)
let with_tmp_stdout ~verbose ~f =
  let tmp_stdout =
    if verbose then None else Some (Filename_unix.temp_file "verilator_run" ".stdout")
  in
  f tmp_stdout;
  Option.iter tmp_stdout ~f:Unix.unlink
;;

(* [wrap_command_with_path_required_to_system_tools] is expected to be an identity
   function in public release. The jane street internal version appends the $PATH variable
   with path to some tools used in the verilator compilation.
*)
let wrap_command_with_path_required_to_system_tools command = command

let run_command_exn ?(verbose = false) command =
  with_tmp_stdout ~verbose ~f:(fun tmp_stdout ->
    if verbose then print_endline command;
    let command =
      match tmp_stdout with
      | Some tmp_stdout -> [%string "%{command} &>%{tmp_stdout}"]
      | None -> command
    in
    let command = wrap_command_with_path_required_to_system_tools command in
    match Unix.system command with
    | Ok () -> ()
    | Error e ->
      let stdout = Option.map tmp_stdout ~f:In_channel.read_all in
      raise_s
        [%message
          (command : string) (e : Unix.Exit_or_signal.error) (stdout : string option)])
;;

let generate_cpp_wrapper
  buffer
  (circuit : Circuit.t)
  (config : Cyclesim.Config.t)
  (verilator_config : Config.t)
  (verilog_name_by_id : Rtl.Ast.Signals_name_map.t)
  =
  let circuit_name = Circuit.name circuit in
  let verilator_threads_name = String.prefix ("vrlt_" ^ circuit_name) 15 in
  let verilator_threadpool_size = Threads.to_string verilator_config.runtime_threads in
  let typ = "V" ^ circuit_name in
  let add_string s = Buffer.add_string buffer (Dedent.string s) in
  add_string
    [%string
      {|
      #include <stdint.h>
      #include "verilated.h"
      #include "verilated_sym_props.h"
      #include "V%{circuit_name}.h"

    |}];
  let internal_signals =
    internal_signals_with_verilog_names circuit config ~verilog_name_by_id
  in
  if List.length internal_signals > 0
  then
    add_string
      [%string
        {|
        #include "V%{circuit_name}_%{circuit_name}.h"
        #include "V%{circuit_name}__Syms.h"

      |}];
  add_string
    [%string
      {|
      extern "C" {

      %{typ} *%{init_name ~circuit_name}() {
          char original_thread_name[16];
          pthread_getname_np(pthread_self(), original_thread_name, sizeof original_thread_name);
          pthread_setname_np(pthread_self(), "%{verilator_threads_name}");

          VerilatedContext *ctx = new VerilatedContext;
          ctx->threads(%{verilator_threadpool_size});

          %{typ} *model = new %{typ}(ctx); // Implicitly initializes ctx threadpool

          pthread_setname_np(pthread_self(), original_thread_name);
          return model;
      }

      void %{eval_name ~circuit_name}(%{typ} *p) {
        p->eval();
      }

      void %{complete_name ~circuit_name}(%{typ} *p){
        p->final();
        auto ctx = p->contextp();
        delete p;
        delete ctx; // we never share contexts
      }
    |}];
  List.iter (Circuit.inputs circuit) ~f:(fun input ->
    let port_name = List.hd_exn (Signal.names input) in
    Buffer.add_string
      buffer
      [%string
        {|
        char* %{input_addr_fn_name ~circuit_name ~port_name}(%{typ} *ptr) {
          return (char*) &(ptr->%{sanitize_port_name port_name});
        }
        |}]);
  List.iter (Circuit.outputs circuit) ~f:(fun output ->
    let port_name = List.hd_exn (Signal.names output) in
    add_string
      [%string
        {|
        const char* %{output_addr_fn_name ~circuit_name ~port_name}(%{typ} *ptr) {
          return (char*) &(ptr->%{sanitize_port_name port_name});
        }
      |}]);
  let () =
    match internal_signals with
    | [] -> ()
    | _ ->
      add_string
        [%string
          {|
          char *%{internal_addr_fn_name ~circuit_name}(%{typ} *ptr, char *p) {
            V%{circuit_name}_%{circuit_name} *%{circuit_name} = ptr->%{circuit_name};
            V%{circuit_name}__Syms* vlSymsp = %{circuit_name}->vlSymsp;
#if VERILATOR_VERSION_INTEGER >= 5044000
            VerilatedVar *var = vlSymsp->__Vscopep_%{circuit_name}->varFind(p);
#else
            VerilatedVar *var = vlSymsp->__Vscope_%{circuit_name}.varFind(p);
#endif

            if (var != NULL) {
              return (char *)var->datap();
            }
            return NULL;
          }
        |}]
  in
  add_string "\n}\n"
;;

external caml_bytes_set16 : Bytes.t -> int -> int -> unit = "%caml_bytes_set16u"
external caml_bytes_set32 : Bytes.t -> int -> int32 -> unit = "%caml_bytes_set32u"
external caml_bytes_set64 : Bytes.t -> int -> int64 -> unit = "%caml_bytes_set64u"
external caml_bytes_get16 : Bytes.t -> int -> int = "%caml_bytes_get16u"
external caml_bytes_get32 : Bytes.t -> int -> int32 = "%caml_bytes_get32u"
external caml_bytes_get64 : Bytes.t -> int -> int64 = "%caml_bytes_get64u"

external caml_bigstring_set8
  :  Bigstring.t
  -> int
  -> char
  -> unit
  = "%caml_ba_unsafe_set_1"

external caml_bigstring_set16
  :  Bigstring.t
  -> int
  -> int
  -> unit
  = "%caml_bigstring_set16u"

external caml_bigstring_set32
  :  Bigstring.t
  -> int
  -> int32
  -> unit
  = "%caml_bigstring_set32u"

external caml_bigstring_set64
  :  Bigstring.t
  -> int
  -> int64
  -> unit
  = "%caml_bigstring_set64u"

external caml_bigstring_get8 : Bigstring.t -> int -> char = "%caml_ba_unsafe_ref_1"
external caml_bigstring_get16 : Bigstring.t -> int -> int = "%caml_bigstring_get16u"
external caml_bigstring_get32 : Bigstring.t -> int -> int32 = "%caml_bigstring_get32u"
external caml_bigstring_get64 : Bigstring.t -> int -> int64 = "%caml_bigstring_get64u"

let bytes_offset_for_data = Bits.Expert.offset_for_data

let copy_from_bytes_to_bigstring ~bit_width ~dst =
  if bit_width <= 8
  then fun src -> caml_bigstring_set8 dst 0 (Bytes.unsafe_get src bytes_offset_for_data)
  else if bit_width <= 16
  then fun src -> caml_bigstring_set16 dst 0 (caml_bytes_get16 src bytes_offset_for_data)
  else if bit_width <= 32
  then fun src -> caml_bigstring_set32 dst 0 (caml_bytes_get32 src bytes_offset_for_data)
  else if bit_width <= 64
  then fun src -> caml_bigstring_set64 dst 0 (caml_bytes_get64 src bytes_offset_for_data)
  else (
    let num_bytes = ceil_div bit_width 8 in
    fun src ->
      Bigstring.From_bytes.unsafe_blit
        ~src
        ~src_pos:bytes_offset_for_data
        ~dst
        ~dst_pos:0
        ~len:num_bytes)
;;

let copy_to_bytes_from_bigstring ~bit_width ~src =
  if bit_width <= 8
  then fun dst -> Bytes.unsafe_set dst bytes_offset_for_data (caml_bigstring_get8 src 0)
  else if bit_width <= 16
  then fun dst -> caml_bytes_set16 dst bytes_offset_for_data (caml_bigstring_get16 src 0)
  else if bit_width <= 32
  then fun dst -> caml_bytes_set32 dst bytes_offset_for_data (caml_bigstring_get32 src 0)
  else if bit_width <= 64
  then fun dst -> caml_bytes_set64 dst bytes_offset_for_data (caml_bigstring_get64 src 0)
  else (
    let num_bytes = ceil_div bit_width 8 in
    fun dst ->
      Bigstring.To_bytes.unsafe_blit
        ~src
        ~src_pos:0
        ~dst
        ~dst_pos:bytes_offset_for_data
        ~len:num_bytes)
;;

let backend_name name = Rtl.Name.For_backend.to_string name
let backend_agnostic_name name = Rtl.Name.For_backend.backend_agnostic_string name

let create_foreign_bindings ?from ~verbose (circuit : Circuit.t) internal_signals =
  let circuit_name = Circuit.name circuit in
  let verilator_ptr =
    foreign ?from (init_name ~circuit_name) (void @-> returning (ptr verilator_t)) ()
  in
  let input_setters =
    List.map (Circuit.inputs circuit) ~f:(fun input ->
      let port_name = List.hd_exn (Signal.names input) in
      let foreign_address =
        foreign
          ?from
          (input_addr_fn_name ~circuit_name ~port_name)
          (ptr verilator_t @-> returning (ptr char))
          verilator_ptr
      in
      let bit_width = Signal.width input in
      let size = ceil_div bit_width 8 in
      let copy_into_verilator =
        copy_from_bytes_to_bigstring
          ~bit_width
          ~dst:(Ctypes.bigarray_of_ptr Ctypes.array1 size Bigarray.Char foreign_address)
      in
      ( port_name
      , fun bits ->
          if Bits.width bits <> Signal.width input
          then
            raise_s
              [%message
                "input port width mismatch!"
                  (port_name : string)
                  ~port_width:(Signal.width input : int)
                  ~value_width:(Bits.width bits : int)];
          copy_into_verilator (Bits.Expert.unsafe_underlying_repr bits) ))
  in
  let init_getter bit_width ~port_name =
    let size = ceil_div bit_width 8 in
    let foreign_address =
      foreign
        ?from
        (output_addr_fn_name ~circuit_name ~port_name)
        (ptr verilator_t @-> returning (ptr char))
        verilator_ptr
    in
    let copy_from_verilator =
      copy_to_bytes_from_bigstring
        ~bit_width
        ~src:(Ctypes.bigarray_of_ptr Ctypes.array1 size Bigarray.Char foreign_address)
    in
    port_name, copy_from_verilator
  in
  let internal_getter_lookup =
    lazy
      (foreign
         ?from
         (internal_addr_fn_name ~circuit_name)
         (ptr verilator_t @-> string @-> returning (ptr char))
         verilator_ptr)
  in
  let to_verilator_vpi_name name =
    (* Empirically, the observed behavior is that 'hierarchical' names with a '$' is
       represented as an escaped identifier (SystemVerilog LRM 5.6.1), and other top-level
       names are reprseented normally. *)
    if String.exists name ~f:(Char.( = ) '$') then [%string "\\%{name} "] else name
  in
  let internal_getter bit_width ~port_name =
    let size = ceil_div bit_width 8 in
    let name = to_verilator_vpi_name port_name in
    let addr_ptr = (Lazy.force internal_getter_lookup) name in
    let copy_from_verilator =
      (* If we couldn't find the node just don't update - usually the case when the shared
         object wasn't generated with the correct annotations. *)
      if Ctypes.is_null addr_ptr
      then (
        if verbose
        then
          print_s
            [%message "Can't find node in verilator, it won't be traced" (name : string)];
        Fn.const ())
      else
        copy_to_bytes_from_bigstring
          ~bit_width
          ~src:(Ctypes.bigarray_of_ptr Ctypes.array1 size Bigarray.Char addr_ptr)
    in
    port_name, copy_from_verilator
  in
  let bits_getters bit_width ~port_name =
    let name, copy_from_verilator = init_getter bit_width ~port_name in
    ( name
    , fun () ->
        let bits = Bits.zero bit_width in
        copy_from_verilator (Bits.Expert.unsafe_underlying_repr bits);
        bits )
  in
  let bits_mutable_getters signal ~port_name ~aliases =
    let width = Signal.width signal in
    let name, copy_from_verilator = internal_getter width ~port_name in
    let bits = Bits.Mutable.create width in
    ( name
    , { signal
      ; getter =
          Signal { bits; update = (fun () -> copy_from_verilator (bits :> Bytes.t)) }
      ; aliases
      } )
  in
  let memory_mutable_getters signal ~size ~port_name ~aliases =
    let name = to_verilator_vpi_name port_name in
    let addr_ptr = (Lazy.force internal_getter_lookup) name in
    (* When converting bit widths from memory we need to round up each memory slot's
       bit_width to read correctly.

       Signals are the smallest of 8-bit unsigned chars (equivalent to uint8_t), 16-bit
       unsigned shorts (uint16_t), 32-bit unsigned longs (uint32_t), or 64-bit unsigned
       long longs (uint64_t) that fits the width of the signal. Signals wider than 64 bits
       are stored as an array of 32-bit uint32_t’s.
    *)
    let unsafe_get64 =
      (* If we couldn't find the node don't do a read update - usually the case when the
         shared object wasn't generated with the correct annotations. *)
      if Ctypes.is_null addr_ptr
      then (
        if verbose
        then
          print_s
            [%message "Can't find node in verilator, it won't be traced" (name : string)];
        fun ~address:_ (_ : int) -> Int64.zero)
      else (
        let pointer = Ctypes.bigarray_of_ptr Ctypes.array1 size Bigarray.Char addr_ptr in
        (* Need to case on signal width instead of just using [unsafe_get_int64_t_le] so
           that we don't read off of the end of the bigstring. For example, if the signal
           width is 8 and we try to read the last element of the memory,
           [unsafe_get_int64_t_le] will read 7 bytes past the end of the bigstring. This
           is mostly fine because we will truncate the returned int64 back to the width of
           the signal in bits, but we could theoretically trigger a page fault (not sure
           if this is actually possible in practice). *)
        let signal_width = Signal.width signal in
        if signal_width <= 8
        then (fun ~address idx ->
          assert (idx = 0);
          let num_bytes_per_entry = 1 in
          Bigstring.unsafe_get_uint8 pointer ~pos:(address * num_bytes_per_entry)
          |> Int64.of_int)
        else if signal_width <= 16
        then (fun ~address idx ->
          assert (idx = 0);
          let num_bytes_per_entry = 2 in
          Bigstring.unsafe_get_uint16_le pointer ~pos:(address * num_bytes_per_entry)
          |> Int64.of_int)
        else if signal_width <= 32
        then (fun ~address idx ->
          assert (idx = 0);
          let num_bytes_per_entry = 4 in
          Bigstring.unsafe_get_uint32_le pointer ~pos:(address * num_bytes_per_entry)
          |> Int64.of_int)
        else (
          let num_bits_per_entry = Int.round_up signal_width ~to_multiple_of:32 in
          let log_bits_per_byte = 3 in
          let num_bytes_per_entry = num_bits_per_entry lsr log_bits_per_byte in
          fun ~address word_idx ->
            let byte_offset =
              let log_bytes_per_word = 3 in
              word_idx lsl log_bytes_per_word
            in
            Bigstring.unsafe_get_int64_t_le
              pointer
              ~pos:((address * num_bytes_per_entry) + byte_offset)))
    in
    port_name, { signal; getter = Memory { unsafe_get64 }; aliases }
  in
  let output_getters =
    List.map (Circuit.outputs circuit) ~f:(fun output ->
      let port_name = List.hd_exn (Signal.names output) in
      let bit_width = Signal.width output in
      bits_getters bit_width ~port_name)
  in
  let internal_getters =
    let signals_and_names = internal_signals in
    List.map signals_and_names ~f:(fun (signal, port_names) ->
      (* Only use the getter for the first alias *)
      let port_names = List.map port_names ~f:backend_name in
      let port_name = List.hd_exn port_names in
      match signal with
      | Signal.Type.Multiport_mem { size; _ } ->
        memory_mutable_getters signal ~size ~port_name ~aliases:port_names
      | _ -> bits_mutable_getters signal ~port_name ~aliases:port_names)
  in
  let complete =
    let f =
      foreign ?from (complete_name ~circuit_name) (ptr verilator_t @-> returning void)
    in
    fun () -> f verilator_ptr
  in
  let eval =
    let f =
      foreign ?from (eval_name ~circuit_name) (ptr verilator_t @-> returning void)
    in
    fun () -> f verilator_ptr
  in
  { eval; input_setters; output_getters; internal_getters; complete }
;;

let create_foreign_bindings_from_dllib
  ~verbose
  circuit
  path_to_shared_lib
  internal_signals
  =
  let filename =
    (* dlopen requires an explicit path name to an existing file. *)
    match Filename_unix.realpath path_to_shared_lib with
    | path -> path
    | exception _ ->
      raise_s
        [%message "Could not find verilator shared library" (path_to_shared_lib : string)]
  in
  let dllib = Dl.dlopen ~filename ~flags:[ RTLD_NOW ] in
  Staged.stage (fun () ->
    create_foreign_bindings ~from:dllib ~verbose circuit internal_signals)
;;

let compile_circuit
  ?build_dir
  ~(verilator_config : Config.t)
  ~config
  ~extra_verilog_files
  ~verilator_args
  ~verilog_contents
  ~circuit
  verilog_name_by_id
  ()
  =
  let ( ^/ ) = Stdlib.Filename.concat in
  let circuit_name = Circuit.name circuit in
  let build_dir =
    match build_dir with
    | None -> Filename_unix.temp_dir circuit_name ""
    | Some x -> x
  in
  let obj_dir = build_dir ^/ "obj_dir" in
  let path_to_cpp_wrapper =
    let filename = build_dir ^/ "wrapper.cpp" in
    let buffer = Buffer.create 1048 in
    generate_cpp_wrapper buffer circuit config verilator_config verilog_name_by_id;
    Stdio.Out_channel.write_all filename ~data:(Buffer.contents buffer);
    filename
  in
  let path_to_verilog =
    let filename = build_dir ^/ Circuit.name circuit ^ ".v" in
    Out_channel.write_all filename ~data:(Rope.to_string verilog_contents);
    filename
  in
  let path_to_static_lib = obj_dir ^/ sprintf "V%s__ALL.a" (Circuit.name circuit) in
  let path_to_shared_lib = obj_dir ^/ sprintf "V%s__ALL.so" (Circuit.name circuit) in
  let verbose = verilator_config.verbose in
  let circuit_name = Circuit.name circuit in
  run_command_exn
    ~verbose
    (Config.verilator_compilation_command
       verilator_config
       ~extra_verilog_files
       ~extra_args:verilator_args
       ~circuit_name
       ~path_to_verilog
       ~obj_dir
       ~path_to_cpp_wrapper);
  run_command_exn
    ~verbose
    (Config.make_compilation_command verilator_config ~circuit_name ~obj_dir);
  run_command_exn
    ~verbose
    (Config.final_link_command
       verilator_config
       ~obj_dir
       ~path_to_shared_lib
       ~path_to_static_lib);
  path_to_shared_lib
;;

let compilation_cache_key ~verilog_contents ~verilator_args ~extra_verilog_files =
  let frame value = [%string "%{String.length value#Int}:%{value}"] in
  let section tag values =
    frame tag :: frame (Int.to_string (List.length values)) :: List.map values ~f:frame
  in
  [ section "verilog" [ verilog_contents ]
  ; section "verilator-args" verilator_args
  ; section "extra-verilog-files" (List.map extra_verilog_files ~f:In_channel.read_all)
  ]
  |> List.concat
  |> String.concat
  |> Md5.digest_string
;;

let compile_circuit_with_cache
  ?(cache = Cache.No_cache)
  ?build_dir
  ~verilator_config
  ~config
  ~extra_verilog_files
  ~verilator_args
  circuit
  =
  let shared_lib, verilog_name_by_id =
    let verilog_contents, verilog_name_by_id =
      (* annotate all the signals that need to be exposed *)
      internal_signals circuit config
      |> List.iter ~f:(fun (s, _) ->
        ignore (Signal.set_comment s "verilator public" : Signal.t));
      match Rtl.create Verilog [ circuit ] with
      | [ { top; subcircuits = _ } ] ->
        Rtl.Circuit_instance.rtl top, Rtl.Circuit_instance.name_map top
      | _ -> raise_s [%message "Circuit too complex - should be flattened"]
    in
    let compile_circuit () =
      compile_circuit
        ?build_dir
        ~verilator_config
        ~config
        ~extra_verilog_files
        ~verilator_args
        ~circuit
        ~verilog_contents
        verilog_name_by_id
        ()
    in
    let options =
      let suffix = Config.label verilator_config in
      suffix ^ ".so"
    in
    let verbose = verilator_config.verbose in
    let check_cached_and_compile ~raise_if_not_found fname =
      if Sys_unix.file_exists_exn fname
      then fname
      else (
        if raise_if_not_found
        then
          raise_s
            [%message
              "Couldn't find file in cache when it was required!" (fname : string)];
        let compiled = compile_circuit () in
        run_command_exn ~verbose (sprintf "cp %s %s" compiled fname);
        fname)
    in
    ( (match cache with
       | No_cache -> compile_circuit ()
       | Hashed { cache_dir; raise_if_not_found } ->
         let md5 =
           compilation_cache_key
             ~verilog_contents:(Rope.to_string verilog_contents)
             ~verilator_args
             ~extra_verilog_files
         in
         let fname = cache_dir ^/ Md5_lib.to_hex md5 ^ "-" ^ options in
         (* Only create the cache directory if we actually need to populate it. On a cache
            hit this avoids requiring write access to the cache directory, which matters
            when the cache was populated elsewhere and is read via a read-only filesystem
            view (e.g. hive workers reading a shared NFS cache). *)
         if not (Sys_unix.file_exists_exn fname)
         then run_command_exn ~verbose (sprintf "mkdir -p %s" cache_dir);
         check_cached_and_compile ~raise_if_not_found fname
       | Explicit { file_name } ->
         check_cached_and_compile ~raise_if_not_found:false file_name)
    , verilog_name_by_id )
  in
  shared_lib, internal_signals_with_verilog_names ~verilog_name_by_id circuit config
;;

let compile_circuit_and_load_shared_object
  ?cache
  ?build_dir
  ?(verilator_config = Config.from_env)
  ?(config = Cyclesim.Config.default)
  ?(extra_verilog_files = [])
  ?(verilator_args = [])
  circuit
  =
  let shared_lib, internal_signals =
    compile_circuit_with_cache
      ?cache
      ?build_dir
      ~verilator_config
      ~config
      ~extra_verilog_files
      ~verilator_args
      circuit
  in
  let create_bindings =
    Staged.unstage
      (create_foreign_bindings_from_dllib
         ~verbose:verilator_config.verbose
         circuit
         shared_lib
         internal_signals)
  in
  create_bindings ()
;;

type internal_memory =
  { name : string
  ; signal : Signal.t
  ; size : int
  }

let find_internal_memories internal_signals =
  List.filter_map internal_signals ~f:(fun (s, names) ->
    match s with
    | Signal.Type.Multiport_mem { size; _ } ->
      Some (List.map names ~f:(fun n -> { name = backend_name n; signal = s; size }))
    | _ -> None)
  |> List.concat
;;

type ports_and_memories =
  { in_ports : (string * Bits.t ref) list
  ; out_ports_before_clock_edge : (string * Bits.t ref) list
  ; out_ports_after_clock_edge : (string * Bits.t ref) list
  ; internal_memories : internal_memory list
  }

let make_ports_and_memories circuit internal_signals =
  let make_port_list signals =
    List.map signals ~f:(fun s ->
      List.hd_exn (Signal.names s), ref (Signal.width s |> Bits.zero))
  in
  { in_ports = make_port_list (Circuit.inputs circuit)
  ; out_ports_before_clock_edge = make_port_list (Circuit.outputs circuit)
  ; out_ports_after_clock_edge = make_port_list (Circuit.outputs circuit)
  ; internal_memories = find_internal_memories internal_signals
  }
;;

let make_read_memories (handle : t) ~ports_and_memories:{ internal_memories; _ } =
  List.map internal_memories ~f:(fun { name; signal = _; size = _ } ->
    let { signal = _; getter; aliases = _ } =
      handle.internal_getters
      |> List.find_exn ~f:(fun a -> String.equal (fst a) name)
      |> snd
    in
    match getter with
    | Memory { unsafe_get64 } -> unsafe_get64
    | Signal _ -> raise_s [%message "BUG: expected memory"])
;;

let infer_clock_names circuit =
  Signal_graph.resolve_clock_domains (Circuit.signal_graph circuit)
  |> Map.data
  |> List.concat_map ~f:(Option.value_map ~default:[] ~f:Signal.names)
  |> List.dedup_and_sort ~compare:String.compare
;;

let validate_clock_names circuit clock_names =
  let input_names =
    Circuit.inputs circuit
    |> List.map ~f:(fun signal -> List.hd_exn (Signal.names signal))
  in
  let input_names = String.Set.of_list input_names in
  let missing_clock_names =
    List.filter clock_names ~f:(fun clock_name -> not (Set.mem input_names clock_name))
  in
  if not (List.is_empty missing_clock_names)
  then
    raise_s
      [%message
        "Specified clock names are not circuit inputs"
          (missing_clock_names : string list)
          ~inferred_clock_names:(infer_clock_names circuit : string list)]
;;

let make_cycle_functions
  (handle : t)
  ~clock_names
  ~ports_and_memories:
    { in_ports; out_ports_before_clock_edge; out_ports_after_clock_edge; _ }
  =
  let make_read_outputs out_ports getters =
    List.map out_ports ~f:(fun (name, value_ref) ->
      let fn = getters |> List.find_exn ~f:(fun a -> String.equal (fst a) name) |> snd in
      fun () -> value_ref := fn ())
  in
  let make_read_internals getters =
    List.filter_map getters ~f:(fun (_, { signal = _; getter; aliases = _ }) ->
      match getter with
      | Memory _ -> None
      | Signal { bits = _; update } -> Some update)
  in
  let make_read_inputs in_ports =
    List.map in_ports ~f:(fun (name, value_ref) ->
      let fn =
        handle.input_setters
        |> List.find_exn ~f:(fun a -> String.equal (fst a) name)
        |> snd
      in
      fun () -> fn value_ref.contents)
  in
  let clocks =
    let in_ports = String.Map.of_alist_exn in_ports in
    List.filter_map clock_names ~f:(fun name ->
      let%map.Option setter =
        List.find handle.input_setters ~f:(fun (a, _) -> String.equal a name)
      in
      let setter = snd setter in
      let width = Bits.width !(Map.find_exn in_ports name) in
      let gnd = Bits.zero width in
      let vdd = Bits.ones width in
      function
      | `Gnd -> setter gnd
      | `Vdd -> setter vdd)
  in
  let cycle_at_clock_edge () =
    List.iter clocks ~f:(fun f -> f `Gnd);
    handle.eval ();
    List.iter clocks ~f:(fun f -> f `Vdd);
    handle.eval ()
  in
  let cycle_before_clock_edge =
    let set_inputs = make_read_inputs in_ports in
    let read_internals = make_read_internals handle.internal_getters in
    let read_outputs =
      make_read_outputs out_ports_before_clock_edge handle.output_getters
    in
    fun () ->
      List.iter set_inputs ~f:(fun f -> f ());
      handle.eval ();
      List.iter read_outputs ~f:(fun f -> f ());
      List.iter read_internals ~f:(fun f -> f ())
  in
  let cycle_after_clock_edge =
    let read_outputs =
      make_read_outputs out_ports_after_clock_edge handle.output_getters
    in
    fun () -> List.iter read_outputs ~f:(fun f -> f ())
  in
  let complete = handle.complete in
  cycle_before_clock_edge, cycle_at_clock_edge, cycle_after_clock_edge, complete
;;

let make_traced circuit internal_signals =
  { Cyclesim.Traced.input_ports =
      List.map (Circuit.inputs circuit) ~f:Cyclesim.Traced.to_io_port
  ; output_ports = List.map (Circuit.outputs circuit) ~f:Cyclesim.Traced.to_io_port
  ; internal_signals =
      List.map internal_signals ~f:(fun (signal, names) ->
        let names = List.map names ~f:backend_agnostic_name in
        { Cyclesim.Traced.signal; mangled_names = names })
  }
;;

let make_lookup_functions
  (handle : t)
  ~read_memories
  ~ports_and_memories:{ internal_memories; _ }
  =
  let internal_memories_table =
    Hashtbl.of_alist_exn
      (module Signal.Type.Uid)
      (List.map2_exn
         read_memories
         internal_memories
         ~f:(fun unsafe_get64 { signal; size; name = _ } ->
           let width = Signal.width signal in
           let memory =
             Cyclesim.Memory.create_from_unsafe_lookup_function ~unsafe_get64 ~size ~width
           in
           Signal.uid signal, memory))
  in
  let lookup_non_mem predicate =
    let map =
      List.fold
        handle.internal_getters
        ~init:(Map.empty (module Signal.Type.Uid))
        ~f:(fun map (_, { signal; getter; aliases = _ }) ->
          if predicate signal
          then (
            match getter with
            | Signal { bits; update = _ } ->
              Map.add_exn
                map
                ~key:(Signal.uid signal)
                ~data:(Cyclesim.Node.create_from_bits_mutable bits)
            | Memory _ ->
              raise_s [%message "BUG: only expected to lookup non-memory signals"])
          else map)
    in
    fun signal_id -> Map.find map signal_id
  in
  let lookup_node_by_id =
    lookup_non_mem (fun s -> not (Signal.Type.is_mem s || Signal.Type.is_reg s))
  in
  let lookup_node (traced : Cyclesim.Traced.internal_signal) =
    lookup_node_by_id (Signal.uid traced.signal)
  in
  let lookup_reg_by_id signal_id =
    (* Register in verilator are read-only. *)
    lookup_non_mem Signal.Type.is_reg signal_id
    |> Option.map ~f:Cyclesim.Reg.read_only_of_node
  in
  let lookup_reg (traced : Cyclesim.Traced.internal_signal) =
    lookup_reg_by_id (Signal.uid traced.signal)
  in
  let lookup_mem (traced : Cyclesim.Traced.internal_signal) =
    Hashtbl.find internal_memories_table (Signal.uid traced.signal)
  in
  lookup_node_by_id, lookup_node, lookup_reg_by_id, lookup_reg, lookup_mem
;;

type simulator_state_functions =
  { cycle_before_clock_edge : unit -> unit
  ; cycle_at_clock_edge : unit -> unit
  ; cycle_after_clock_edge : unit -> unit
  ; lookup_node_by_id : Signal.Type.Uid.t -> Cyclesim.Node.t option
  ; lookup_node : Cyclesim.Traced.internal_signal -> Cyclesim.Node.t option
  ; lookup_reg_by_id : Signal.Type.Uid.t -> Cyclesim.Reg.t option
  ; lookup_reg : Cyclesim.Traced.internal_signal -> Cyclesim.Reg.t option
  ; lookup_mem : Cyclesim.Traced.internal_signal -> Cyclesim.Memory.t option
  ; complete : unit -> unit
  }

let make_simulator_state_functions handle ~clock_names ~ports_and_memories =
  let read_memories = make_read_memories handle ~ports_and_memories in
  let cycle_before_clock_edge, cycle_at_clock_edge, cycle_after_clock_edge, complete =
    make_cycle_functions handle ~clock_names ~ports_and_memories
  in
  let lookup_node_by_id, lookup_node, lookup_reg_by_id, lookup_reg, lookup_mem =
    make_lookup_functions handle ~read_memories ~ports_and_memories
  in
  { cycle_before_clock_edge
  ; cycle_at_clock_edge
  ; cycle_after_clock_edge
  ; lookup_node_by_id
  ; lookup_node
  ; lookup_reg_by_id
  ; lookup_reg
  ; lookup_mem
  ; complete
  }
;;

let create
  ?cache
  ?build_dir
  ?(verilator_config = Config.from_env)
  ?(config = Cyclesim.Config.default)
  ?(extra_verilog_files = [])
  ?(verilator_args = [])
  ?clock_names
  circuit
  =
  let clock_names =
    match clock_names with
    | Some clock_names ->
      validate_clock_names circuit clock_names;
      clock_names
    | None -> infer_clock_names circuit
  in
  let shared_object, internal_signals =
    compile_circuit_with_cache
      ?cache
      ?build_dir
      ~verilator_config
      ~config
      ~extra_verilog_files
      ~verilator_args
      circuit
  in
  let ports_and_memories = make_ports_and_memories circuit internal_signals in
  let create_handle =
    Staged.unstage
      (create_foreign_bindings_from_dllib
         ~verbose:verilator_config.verbose
         circuit
         shared_object
         internal_signals)
  in
  let create_fresh_state () =
    make_simulator_state_functions (create_handle ()) ~clock_names ~ports_and_memories
  in
  let state = ref (create_fresh_state ()) in
  let reset () =
    !state.complete ();
    state := create_fresh_state ()
  in
  Cyclesim.Private.create
    ?circuit:(if config.store_circuit then Some circuit else None)
    ~in_ports:ports_and_memories.in_ports
    ~out_ports_before_clock_edge:ports_and_memories.out_ports_before_clock_edge
    ~out_ports_after_clock_edge:ports_and_memories.out_ports_after_clock_edge
    ~reset
    ~clock_mode:`All_one_domain
    ~clock_signal_uids:(Signal_graph.clock_signal_uids (Circuit.signal_graph circuit))
    ~clocks_aligned:(Fn.const true)
    ~cycle_multiple:1
    ~cycle_check:Fn.id
    ~cycle_before_clock_edge:(fun () -> !state.cycle_before_clock_edge ())
    ~cycle_at_clock_edge:(fun () -> !state.cycle_at_clock_edge ())
    ~cycle_after_clock_edge:(fun () -> !state.cycle_after_clock_edge ())
    ~traced:(make_traced circuit internal_signals)
    ~lookup_node_by_id:(fun s -> !state.lookup_node_by_id s)
    ~lookup_node:(fun s -> !state.lookup_node s)
    ~lookup_reg_by_id:(fun s -> !state.lookup_reg_by_id s)
    ~lookup_reg:(fun s -> !state.lookup_reg s)
    ~lookup_mem:(fun s -> !state.lookup_mem s)
    ()
;;

module For_testing = struct
  let compilation_cache_key ~verilog_contents ~verilator_args ~extra_verilog_files =
    compilation_cache_key ~verilog_contents ~verilator_args ~extra_verilog_files
    |> Md5_lib.to_hex
  ;;
end

module With_interface (I : Hardcaml.Interface.S) (O : Hardcaml.Interface.S) = struct
  module Circuit = Circuit.With_interface (I) (O)

  let create_shared_object
    ?cache:_
    ?build_dir
    ?(verilator_config = Config.from_env)
    ?(config = Cyclesim.Config.default)
    ?(extra_verilog_files = [])
    ?(verilator_args = [])
    create_fn
    =
    let circuit = Circuit.create_exn ~name:"simulation" create_fn in
    let shared_lib, _verilog_name_by_id =
      compile_circuit_with_cache
        ~cache:No_cache
        ?build_dir
        ~verilator_config
        ~config
        ~extra_verilog_files
        ~verilator_args
        circuit
    in
    shared_lib
  ;;

  let create
    ?cache
    ?build_dir
    ?verilator_config
    ?config
    ?extra_verilog_files
    ?verilator_args
    ?clock_names
    create_fn
    =
    let circuit = Circuit.create_exn ~name:"simulation" create_fn in
    let ignore_missing_fields t_list ~of_alist list =
      List.map t_list ~f:(fun (n, w) ->
        match List.find list ~f:(fun a -> String.equal n (fst a)) with
        | None -> n, ref (Bits.zero w)
        | Some x -> x)
      |> of_alist
    in
    Cyclesim.Private.coerce
      (create
         ?cache
         ?build_dir
         ?verilator_config
         ?config
         ?extra_verilog_files
         ?verilator_args
         ?clock_names
         circuit)
      ~to_input:
        (ignore_missing_fields
           (I.to_list I.port_names_and_widths)
           ~of_alist:I.Unsafe_assoc_by_port_name.of_alist)
      ~to_output:
        (ignore_missing_fields
           (O.to_list O.port_names_and_widths)
           ~of_alist:O.Unsafe_assoc_by_port_name.of_alist)
  ;;
end
