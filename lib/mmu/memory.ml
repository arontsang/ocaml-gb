type t = {
  registers: Registers.t;
}

type memory_address = {
  t: Stdint.Uint16.t;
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
