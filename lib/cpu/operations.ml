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

let read_word_from_program (memory: Memory.t): Stdint.Uint16.t =
  let pc = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
  let pc = Memory.address_from_word pc in
  Memory.read_word memory pc

let jump_relative (memory: Memory.t): unit =
  let offset = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
  let offset = Memory.address_from_word offset in
  let offset = Memory.read_byte memory offset in
  let offset = Stdint.Uint8.to_int8 offset in
  let offset = Stdint.Int8.to_int offset in
  let pc = !(memory.registers.pc) in
  let pc = Stdint.Uint16.to_int pc in
  let pc = offset + pc in
  let pc = Stdint.Uint16.of_int pc in
  memory.registers.pc := pc
let advance_pc (memory: Memory.t)(size: int): unit =
  let (+) = Stdint.Uint16.(+) in
  let size = Stdint.Uint16.of_int size in
  memory.registers.pc := !(memory.registers.pc) + size
let daa (memory: Memory.t): unit =
  let value = Memory.read_byte memory (Memory.address_from_register Registers.register_a) in
  let value = Stdint.Uint8.to_int value in
  let half_carry = Registers.get_flag memory.registers Registers.HalfCarry in
  let carry = Registers.get_flag memory.registers Registers.Carry in
  let subtract = Registers.get_flag memory.registers Registers.Subtract in
  let correction = 0 in
  let (&) = Int.logand in
  let correction = if (value & 0x0F) > 0x09 || half_carry then
      Int.logor correction 0x06
    else
      correction in
  let correction = if value > 0x99 || carry then
      Int.logor correction 0x60
    else
      correction in
  let value = if subtract == false then
      value + correction
    else
      value - correction in
  let _ = Registers.set_flag memory.registers Registers.HalfCarry false in
  let _ = Registers.set_flag memory.registers Registers.Carry (correction >= 0x60) in
  let _ = Registers.set_flag memory.registers Registers.Zero (value == 0) in
  let value = Stdint.Uint8.of_int value in
  Memory.write_byte memory (Memory.address_from_register Registers.register_a) value
