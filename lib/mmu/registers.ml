
type t = {
  pc: Stdint.Uint16.t ref;
  data : (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t;
}


type address = {
  offset: Stdint.Uint8.t;
}


let create () : t =
  let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 11 in
  {
    pc = ref (Stdint.Uint16.of_int 0x0150);
    data;
  }

let register_a = { offset = Stdint.Uint8.of_int 0 }
let register_f = { offset = Stdint.Uint8.of_int 1 }

let register_b = { offset = Stdint.Uint8.of_int 2 }
let register_c = { offset = Stdint.Uint8.of_int 3 }

let register_d = { offset = Stdint.Uint8.of_int 4 }
let register_e = { offset = Stdint.Uint8.of_int 5 }

let register_h = { offset = Stdint.Uint8.of_int 6 }
let register_l = { offset = Stdint.Uint8.of_int 7 }

let register_sp = { offset = Stdint.Uint8.of_int 8 }


let register_flags = { offset = Stdint.Uint8.of_int 10 }

let register_af = register_a
let register_bc = register_b
let register_de = register_d
let register_hl = register_h

let write_byte (registers: t) (address: address) (value: Stdint.Uint8.t) =
  let offset = Stdint.Uint8.to_int address.offset in
  let value = Stdint.Uint8.to_int value in
  let value = char_of_int value in
  Bigarray.Array1.set registers.data offset value
let write_word (registers: t) (address: address) (value: Stdint.Uint16.t) =
  let offset = Stdint.Uint8.to_int address.offset in
  let lower = Stdint.Uint16.to_int (Stdint.Uint16.logand value (Stdint.Uint16.of_int 0x00FF)) in
  let lower = char_of_int lower in
  let upper = Stdint.Uint16.to_int (Stdint.Uint16.shift_right value 8) in
  let upper = char_of_int upper in
  Bigarray.Array1.set registers.data offset lower;
  Bigarray.Array1.set registers.data (offset + 1) upper

let read_byte (registers: t) (address: address) : Stdint.Uint8.t =
  let offset = Stdint.Uint8.to_int address.offset in
  let value = Bigarray.Array1.get registers.data offset in
  Stdint.Uint8.of_int (int_of_char value)
let read_word (registers: t) (address: address) : Stdint.Uint16.t =
  let offset = Stdint.Uint8.to_int address.offset in
  let lower = Bigarray.Array1.get registers.data offset in
  let upper = Bigarray.Array1.get registers.data (offset + 1) in
  let lower = Stdint.Uint16.of_int (int_of_char lower) in
  let upper = Stdint.Uint16.of_int (int_of_char upper) in
  let upper = Stdint.Uint16.shift_left upper 8 in
  Stdint.Uint16.logor lower upper

type flags = Zero | Subtract | HalfCarry | Carry

let flag_mask (flag: flags): Stdint.Uint8.t =
  match flag with
  | Zero -> Stdint.Uint8.of_int 0x80
  | Subtract -> Stdint.Uint8.of_int 0x40
  | HalfCarry -> Stdint.Uint8.of_int 0x20
  | Carry -> Stdint.Uint8.of_int 0x10

let set_flag (registers: t) (flag: flags) (value: bool) : unit =
  let flags_value = read_byte registers register_f in
  let flag_bit = flag_mask flag
  in
  let flags_value =
    if value then
      Stdint.Uint8.logor flags_value flag_bit
    else
      Stdint.Uint8.logand flags_value (Stdint.Uint8.lognot flag_bit)
  in
  write_byte registers register_f flags_value
let get_flag (registers: t) (flag: flags) : bool =
  let flags_value = read_byte registers register_f in
  let flags_int = Stdint.Uint8.to_int flags_value in
  let flag_bit =
    match flag with
    | Zero -> 7
    | Subtract -> 6
    | HalfCarry -> 5
    | Carry -> 4
  in
  (flags_int land (1 lsl flag_bit)) <> 0
