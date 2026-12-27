(** Set the selector to read *)
let select = Caravan_io.Port.write (Uint16 LE) 0x0510

(** The data register is 8-bit wide in IOport mode *)
let read_data t = Caravan_io.Port.read8 t 0x0511

(** Skip data at the first NUL byte in a string *)
let trim s = match String.index_opt s '\000' with
  | None -> s
  | Some i -> String.sub s 0 i

(** DMA commands *)
module DMA = struct
  module Control = struct
    let error = 1l
    let read = 2l
    let _skip = 4l
    let select = 8l
    let write = 16l
  end

  (** Build a proper select command *)
  let select index = Int32.shift_left (Int32.of_int index) 16 |> Int32.logor Control.select

  (** Send a DMA request *)
  let send req =
    let addr = Caravan_io.Buffer.addr req in
    Caravan_io.Int.hi32 addr |> Caravan_io.Port.write (Uint32 BE) 0x0514;
    Caravan_io.Int.lo32 addr |> Caravan_io.Port.write (Uint32 BE) 0x0518;
    let rec sync = function
      | 0 -> failwith "Fw_cfg.DMA.send: operation timed out"
      | rem -> match Caravan_io.Buffer.read (Uint32 BE) req 0 with
          | 0l -> ()
          | control when Int32.logand control Control.error <> 0l ->
              failwith "Fw_cfg.DMA.send: operation failed"
          | _ -> sync (rem - 1) in
    sync 1_000_000

  (** Read data into a buffer *)
  let read index buf =
    let req = Caravan_io.Buffer.create 16 in
    select index |> Int32.logor Control.read |> Caravan_io.Buffer.write (Uint32 BE) req 0;
    Caravan_io.Buffer.(length buf |> Int32.of_int |> write (Uint32 BE) req 4);
    Caravan_io.Buffer.(addr buf |> write (Uint64 BE) req 8);
    send req

  (** Write data from a buffer *)
  let write index buf =
    let req = Caravan_io.Buffer.create 16 in
    select index |> Int32.logor Control.write |> Caravan_io.Buffer.write (Uint32 BE) req 0;
    Caravan_io.Buffer.(length buf |> Int32.of_int |> write (Uint32 BE) req 4);
    Caravan_io.Buffer.(addr buf |> write (Uint64 BE) req 8);
    send req
end

module File = struct
  type t = { size : int32; select : int; _reserved : int; name : string }

  (** List all [fw_cfg] files *)
  let list () =
    select 0x0019;
    let count = read_data (Uint32 BE) |> Int32.to_int in
    let h = Hashtbl.create count in
    let read_entry () =
      let size = read_data (Uint32 BE) in
      let select = read_data (Uint16 BE) in
      let _reserved = read_data (Uint16 BE) in
      let name = read_data (String 56) |> trim in
      Hashtbl.add h name { size; select; _reserved; name } in
    for _ = 1 to count do read_entry () done;
    h

  let name { name; _ } = name

  let size { size; _ } = size

  let read file dst =
    if Int32.unsigned_to_int file.size |> Option.get > Caravan_io.Buffer.length dst
    then invalid_arg "Fw_cfg.File.read";
    DMA.read file.select dst

  let write file src =
    if Int32.unsigned_to_int file.size |> Option.get <> Caravan_io.Buffer.length src
    then invalid_arg "Fw_cfg.File.write";
    DMA.write file.select src
end

type feature = [`DMA]
type features = { dma : bool }
type t = features * (string, File.t) Hashtbl.t

let init () =
  select 0x0000;
  assert (read_data (String 4) = "QEMU");
  select 0x0001;
  (* DMA support is encoded in bit 1 of the feature bitmap, so we are fine with reading a single
     byte from it. *)
  let dma = (read_data Uint8 |> Char.code) land 2 <> 0 in
  ({ dma }, File.list ())

let supports ({ dma }, _) = function
  | `DMA -> dma

let find_file (_, h) = Hashtbl.find h

let find_file_opt (_, h) = Hashtbl.find_opt h
