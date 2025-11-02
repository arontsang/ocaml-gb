
type t = {
  registers: Registers.t;
  memory: (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t;
}


type memory_address = {
  offset: Stdint.Uint16.t;
}

let create  (): t =
{
  registers = Registers.create ();
  memory = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 65536;
}



type address =
  | MainMemory of memory_address
  | Register of Registers.address

let address_from_word (word: Stdint.Uint16.t) : address =
  let addr = { offset = word } in
  MainMemory(addr)

let address_from_register (reg: Registers.address) : address =
  Register(reg)

let write_byte (memory: t) (addr: address) (value: Stdint.Uint8.t) =
  match addr with
  | Register(addr) ->
    Registers.write_byte memory.registers addr value
  | MainMemory(addr) ->
    let offset = Stdint.Uint16.to_int addr.offset in
    let value = Stdint.Uint8.to_int value in
    let value = char_of_int value in
    Bigarray.Array1.set memory.memory offset value
let write_word (memory: t) (addr: address) (value: Stdint.Uint16.t) =
  match addr with
  | Register(addr) ->
    Registers.write_word memory.registers addr value
  | MainMemory(address) ->
    let offset = Stdint.Uint16.to_int address.offset in
    let lower = Stdint.Uint16.to_int (Stdint.Uint16.logand value (Stdint.Uint16.of_int 0x00FF)) in
    let lower = char_of_int lower in
    let upper = Stdint.Uint16.to_int (Stdint.Uint16.shift_right value 8) in
    let upper = char_of_int upper in
    Bigarray.Array1.set memory.memory offset lower;
    Bigarray.Array1.set memory.memory (offset + 1) upper
let read_byte (memory: t) (addr: address) : Stdint.Uint8.t =
  match addr with
  | Register(addr) ->
    Registers.read_byte memory.registers addr
  | MainMemory(address) ->
    let offset = Stdint.Uint16.to_int address.offset in
    let value = Bigarray.Array1.get memory.memory offset in
    Stdint.Uint8.of_int (int_of_char value)
let read_word (memory: t) (addr: address) : Stdint.Uint16.t =
  match addr with
  | Register(addr) ->
    Registers.read_word memory.registers addr
  | MainMemory(address) ->
    let offset = Stdint.Uint16.to_int address.offset in
    let lower = Bigarray.Array1.get memory.memory offset in
    let upper = Bigarray.Array1.get memory.memory (offset + 1) in
    let lower = Stdint.Uint16.of_int (int_of_char lower) in
    let upper = Stdint.Uint16.of_int (int_of_char upper) in
    let upper = Stdint.Uint16.shift_left upper 8 in
    Stdint.Uint16.logor lower upper
