
type t = {
  registers: Registers.t;
  memory: (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t;
}


type memory_address = {
  t: Stdint.Uint16.t;
}

let create  (): t =
{
  registers = Registers.create ();
  memory = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 65536;
}



type address =
  | MainMemory of memory_address
  | Register of Registers.address

let write_byte (memory: t) (addr: address) (value: Stdint.Uint8.t) =
  match addr with
  | Register(addr) ->
    Registers.write_byte memory.registers addr value
  | MainMemory(_addr) ->
    failwith "Not implemented"
let write_word (memory: t) (addr: address) (value: Stdint.Uint16.t) =
  match addr with
  | Register(addr) ->
    Registers.write_word memory.registers addr value
  | MainMemory(_addr) ->
    failwith "Not implemented"
let read_byte (memory: t) (addr: address) : Stdint.Uint8.t =
  match addr with
  | Register(addr) ->
    Registers.read_byte memory.registers addr
  | MainMemory(_addr) ->
    failwith "Not implemented"
let read_word (memory: t) (addr: address) : Stdint.Uint16.t =
  match addr with
  | Register(addr) ->
    Registers.read_word memory.registers addr
  | MainMemory(_addr) ->
    failwith "Not implemented"
