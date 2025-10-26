
type t = {
  data : Bigstringaf.t;
}



type address = {
  offset: Stdint.Uint8.t;
}

let create () : t =
  let data = Bigstringaf.create 9 in
  { data }

let register_a = { offset = Stdint.Uint8.of_int 0 }
let register_f = { offset = Stdint.Uint8.of_int 1 }

let register_b = { offset = Stdint.Uint8.of_int 2 }
let register_c = { offset = Stdint.Uint8.of_int 3 }

let register_d = { offset = Stdint.Uint8.of_int 4 }
let register_e = { offset = Stdint.Uint8.of_int 5 }

let register_h = { offset = Stdint.Uint8.of_int 6 }
let register_l = { offset = Stdint.Uint8.of_int 7 }

let register_flags = { offset = Stdint.Uint8.of_int 8 }

let register_af = register_a
let register_bc = register_b
let register_de = register_d
let register_hl = register_h

let write_byte (registers: t) (address: address) (value: Stdint.Uint8.t) =
  let offset = Stdint.Uint8.to_int address.offset in
  let value = Stdint.Uint8.to_int value in
  let value = char_of_int value in
  Bigstringaf.set registers.data offset value
let write_word (registers: t) (address: address) (value: Stdint.Uint16.t) =
  let offset = Stdint.Uint8.to_int address.offset in
  let value = Stdint.Uint16.to_int value in
  Bigstringaf.set_int16_le registers.data offset value

let read_byte (registers: t) (address: address) : Stdint.Uint8.t =
  let offset = Stdint.Uint8.to_int address.offset in
  let value = Bigstringaf.get registers.data offset in
  Stdint.Uint8.of_int (int_of_char value)
let read_word (registers: t) (address: address) : Stdint.Uint16.t =
  let offset = Stdint.Uint8.to_int address.offset in
  let value = Bigstringaf.get_int16_le registers.data offset in
  Stdint.Uint16.of_int value

type flags = Zero | Subtract | HalfCarry | Carry

let set_flag (registers: t) (flag: flags) (value: bool) : unit =
  let flags_value = read_byte registers register_f in
  let flags_int = Stdint.Uint8.to_int flags_value in
  let flag_bit =
    match flag with
    | Zero -> 7
    | Subtract -> 6
    | HalfCarry -> 5
    | Carry -> 4
  in
  let new_flags_int =
    if value then
      flags_int lor (1 lsl flag_bit)
    else
      flags_int land lnot (1 lsl flag_bit)
  in
  let new_flags_value = Stdint.Uint8.of_int new_flags_int in
  write_byte registers register_f new_flags_value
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
