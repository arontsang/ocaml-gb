
type t =
  | NoOperation
  | Load of (Memory.address * Memory.address)
  | IncrementByte of (Registers.address)
  | IncrementWord of (Registers.address)
  | DecrementByte of (Registers.address)
  | DecrementWord of (Registers.address)


let add_byte (memory: Memory.t) (left: Memory.address) (right: Memory.address) (dst: Memory.address) =
  let left = Memory.read_byte memory left in
  let right = Memory.read_byte memory right in
  let left = Stdint.Uint8.to_int left in
  let right = Stdint.Uint8.to_int right in
  let result = left + right in
  let carry = result > 0xFF in
  let (&) = Int.logand in
  let half_carry = (left & 0x0F) + (right & 0x0F) > 0x0F in
  Registers.set_flag memory.registers Registers.HalfCarry half_carry;
  Registers.set_flag memory.registers Registers.Carry carry;
  Registers.set_flag memory.registers Registers.Subtract false;
  Memory.write_byte memory dst (Stdint.Uint8.of_int result)

let add_word (memory: Memory.t) (left: Memory.address) (right: Memory.address) (dst: Memory.address) =
  let left = Memory.read_word memory left in
  let right = Memory.read_word memory right in
  let left = Stdint.Uint16.to_int left in
  let right = Stdint.Uint16.to_int right in
  let result = left + right in
  let carry = result > 0xFFFF in
  let (&) = Int.logand in
  let half_carry = (left & 0x0FFF) + (right & 0x0FFF) > 0x0FFF in
  Registers.set_flag memory.registers Registers.HalfCarry half_carry;
  Registers.set_flag memory.registers Registers.Carry carry;
  Registers.set_flag memory.registers Registers.Subtract false;
  Memory.write_word memory dst (Stdint.Uint16.of_int result)


let sub_byte (memory: Memory.t) (left: Memory.address) (right: Memory.address) (dst: Memory.address) =
  let left = Memory.read_byte memory left in
  let right = Memory.read_byte memory right in
  let left = Stdint.Uint8.to_int left in
  let right = Stdint.Uint8.to_int right in
  let result = left - right in
  let carry = right > left in
  let (&) = Int.logand in
  let half_carry = (left & 0x0F) < (right & 0x0F) in
  Registers.set_flag memory.registers Registers.HalfCarry half_carry;
  Registers.set_flag memory.registers Registers.Carry carry;
  Registers.set_flag memory.registers Registers.Subtract true;
  Registers.set_flag memory.registers Registers.Zero (result == 0);
  Memory.write_byte memory dst (Stdint.Uint8.of_int result)


let load_byte (memory: Memory.t) (src: Memory.address) (dst: Memory.address) =
  let value = Memory.read_byte memory src in
  Memory.write_byte memory dst value

let load_word (memory: Memory.t) (src: Memory.address) (dst: Memory.address) =
  let value = Memory.read_word memory src in
  Memory.write_word memory dst value

let increment_word (memory: Memory.t) (src: Registers.address) =
  let (+) = Stdint.Uint16.(+) in
  let src = Memory.address_from_register src in
  let value = Memory.read_word memory src in
  let value = Stdint.Uint16.one + value in
  Memory.write_word memory src value
let decrement_word (memory: Memory.t) (src: Registers.address) =
  let (-) = Stdint.Uint16.(-) in
  let src = Memory.address_from_register src in
  let value = Memory.read_word memory src in
  let value = value - Stdint.Uint16.one in
  Memory.write_word memory src value

let increment_byte(memory: Memory.t) (src: Registers.address): unit =
  let (+) = Stdint.Uint8.(+) in
  let src = Memory.address_from_register src in
  let value = Memory.read_byte memory src in
  let value = Stdint.Uint8.one + value in
  Memory.write_byte memory src value
let decrement_byte(memory: Memory.t) (src: Registers.address): unit =
  let (-) = Stdint.Uint8.(-) in
  let src = Memory.address_from_register src in
  let value = Memory.read_byte memory src in
  let value = value - Stdint.Uint8.one in
  Memory.write_byte memory src value
let rotate_left_carry(memory: Memory.t) (target: Registers.address): unit =
  let target = Memory.address_from_register target in
  let value = Memory.read_byte memory target in
  let (+) = Stdint.Uint8.(+) in
  let carry = Stdint.Uint8.logand value (Stdint.Uint8.of_int 128) in
  let carry = Stdint.Uint8.shift_right carry 7 in
  let value = Stdint.Uint8.shift_left value 1 in
  let value = value + carry in
  Memory.write_byte memory target value;
  let ( * ) = Stdint.Uint8.( * ) in
  let flags = Memory.address_from_register Registers.register_flags in
  let flag_values = Stdint.Uint8.of_int 16 in
  let flag_values = carry * flag_values in
  Memory.write_byte memory flags flag_values
let rotate_left(memory: Memory.t) (target: Registers.address): unit =
  let target = Memory.address_from_register target in
  let value = Memory.read_byte memory target in
  let carry = Stdint.Uint8.logand value (Stdint.Uint8.of_int 128) in
  let carry = Stdint.Uint8.shift_right carry 7 in
  let value = Stdint.Uint8.shift_left value 1 in
  Memory.write_byte memory target value;
  let ( * ) = Stdint.Uint8.( * ) in
  let flags = Memory.address_from_register Registers.register_flags in
  let flag_values = Stdint.Uint8.of_int 16 in
  let flag_values = carry * flag_values in
  Memory.write_byte memory flags flag_values
let rotate_right_carry (memory: Memory.t)(target: Registers.address): unit =
  let target = Memory.address_from_register target in
  let value = Memory.read_byte memory target in
  let carry = Stdint.Uint8.logand value Stdint.Uint8.one in
  let ( * ) = Stdint.Uint8.( * ) in
  let flags = Memory.address_from_register Registers.register_flags in
  let flag_values = Stdint.Uint8.of_int 16 in
  let flag_values = carry * flag_values in
  Memory.write_byte memory flags flag_values;
  let (+) = Stdint.Uint8.(+) in
  let carry = Stdint.Uint8.shift_left carry 7 in
  let value = Stdint.Uint8.shift_right value 1 in
  let value = value + carry in
  Memory.write_byte memory target value
let rotate_right (memory: Memory.t)(target: Registers.address): unit =
  let target = Memory.address_from_register target in
  let value = Memory.read_byte memory target in
  let carry = Stdint.Uint8.logand value Stdint.Uint8.one in
  let ( * ) = Stdint.Uint8.( * ) in
  let flags = Memory.address_from_register Registers.register_flags in
  let flag_values = Stdint.Uint8.of_int 16 in
  let flag_values = carry * flag_values in
  Memory.write_byte memory flags flag_values;
  let value = Stdint.Uint8.shift_right value 1 in
  let value = value in
  Memory.write_byte memory target value

let fetch_execute (memory: Memory.t): unit =
  let pc = memory.registers.pc in
  let op = Memory.read_byte memory (Memory.address_from_word pc) in
  let op = Stdint.Uint8.to_int op in
  match (op) with
  | 0x00 -> ()


  | 0x03 -> (* inc bc *)
    increment_word memory Registers.register_bc
  | 0x18 -> (* inc de *)
    increment_word memory (Registers.register_de)
  | 0x28 -> (* inc hl *)
    increment_word memory (Registers.register_hl)
  | 0x38 -> (* inc sp *)
    increment_word memory (Registers.register_sp)
  | 0x0B -> (* inc bc *)
    increment_word memory (Registers.register_bc)
  | 0x1B -> (* inc de *)
    increment_word memory (Registers.register_de)
  | 0x2B -> (* inc hl *)
    increment_word memory (Registers.register_hl)
  | 0x3B -> (* inc sp *)
    increment_word memory (Registers.register_sp)


  | 0x04 -> (* inc bc *)
    increment_byte memory Registers.register_b
  | 0x05 -> (* inc bc *)
    decrement_byte memory Registers.register_b
  | 0x06 -> (* inc bc *)
    let source = Stdint.Uint16.add memory.registers.pc Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_b in
    load_byte memory source destination


  | 0x07 -> (* rlca *)
    rotate_left_carry memory Registers.register_a
  | 0x0F -> (* rrca *)
    rotate_right_carry memory Registers.register_a
  | 0x17 -> (* rla *)
    rotate_left memory Registers.register_a
  | 0x1F -> (* rra *)
    rotate_right memory Registers.register_a
  | 0x01 -> (* ld bc, imm16 *)
    let source = Stdint.Uint16.add memory.registers.pc Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_bc in
    load_word memory source destination
  | 0x02 -> (* ld bc, a *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_bc) in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_a in
    load_byte memory source destination
  | 0x11 -> (* ld de, imm16 *)
    let source = Stdint.Uint16.add memory.registers.pc Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_de in
    load_word memory source destination
  | 0x12 -> (* ld de, a *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_de) in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_a in
    load_word memory source destination
  | 0x21 -> (* ld hl, imm16 *)
    let source = Stdint.Uint16.add memory.registers.pc Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_hl in
    load_word memory source destination
  (* | 0x22 -> (* ld hl, a *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_a in
    Load (source, destination) *)

  | 0x08 -> (* load sp *)
    let address = Stdint.Uint16.add memory.registers.pc Stdint.Uint16.one in
    let address = Memory.address_from_word address in
    load_word memory address (Memory.address_from_register Registers.register_sp)
  | 0x0A -> (* ld a, [r16mem] *)
    let source = Memory.address_from_register Registers.register_a in
    let destination = Memory.read_word memory (Memory.address_from_register Registers.register_bc) in
    let destination = Memory.address_from_word destination in
    load_word memory source destination
  | _ -> raise (Failure "Unrecognized instruction")
