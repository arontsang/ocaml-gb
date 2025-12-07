
type t = {
  (* foo: int; *)
  add_byte: Memory.address -> Memory.address -> Memory.address -> unit;
  add_word: Memory.address -> Memory.address -> Memory.address -> unit;
  sub_byte: Memory.address -> Memory.address -> Memory.address -> unit;
  load_byte: Memory.address -> Memory.address -> unit;
  load_word: Memory.address -> Memory.address -> unit;
  increment_word: Registers.address -> unit;
  decrement_word: Registers.address -> unit;
  increment_byte: Registers.address -> unit;
  decrement_byte: Registers.address -> unit;
  rotate_left_carry: Registers.address -> unit;
  rotate_left: Registers.address -> unit;
  rotate_right_carry: Registers.address -> unit;
  rotate_right: Registers.address -> unit;
  read_word_from_program: unit ->  Stdint.Uint16.t;
  jump_relative: unit ->  unit;
  advance_pc: int -> unit;
  daa: unit ->  unit;
};;


let make(memory: Memory.t) =
{
  add_byte = (fun (left: Memory.address) (right: Memory.address) (dst: Memory.address) ->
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
  );
  add_word = (fun(left: Memory.address) (right: Memory.address) (dst: Memory.address) ->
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
    Memory.write_word memory dst (Stdint.Uint16.of_int result);
  );
  sub_byte = (fun(left: Memory.address) (right: Memory.address) (dst: Memory.address) ->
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
  );
  load_byte = (fun(src: Memory.address) (dst: Memory.address) ->
    let value = Memory.read_byte memory src in
    Memory.write_byte memory dst value
  );
  load_word = (fun(src: Memory.address) (dst: Memory.address) ->
    let value = Memory.read_word memory src in
    Memory.write_word memory dst value
  );
  increment_word = (fun (src: Registers.address) ->
    let (+) = Stdint.Uint16.(+) in
    let src = Memory.address_from_register src in
    let value = Memory.read_word memory src in
    let value = Stdint.Uint16.one + value in
    Memory.write_word memory src value
  );
  decrement_word = (fun (src: Registers.address) ->
    let (-) = Stdint.Uint16.(-) in
    let src = Memory.address_from_register src in
    let value = Memory.read_word memory src in
    let value = value - Stdint.Uint16.one in
    Memory.write_word memory src value
  );
  increment_byte = (fun (src: Registers.address) ->
    let (+) = Stdint.Uint8.(+) in
    let src = Memory.address_from_register src in
    let value = Memory.read_byte memory src in
    let value = Stdint.Uint8.one + value in
    Memory.write_byte memory src value
  );
  decrement_byte = (fun (src: Registers.address) ->
    let (-) = Stdint.Uint8.(-) in
    let src = Memory.address_from_register src in
    let value = Memory.read_byte memory src in
    let value = value - Stdint.Uint8.one in
    Memory.write_byte memory src value
  );
  rotate_left_carry = (fun (target: Registers.address) ->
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
  );
  rotate_left = (fun (target: Registers.address) ->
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
  );
  rotate_right_carry = (fun (target: Registers.address) ->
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
  );
  rotate_right = (fun (target: Registers.address) ->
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
  );
  read_word_from_program = (fun (): Stdint.Uint16.t ->
    let pc = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let pc = Memory.address_from_word pc in
    Memory.read_word memory pc
  );
  jump_relative = (fun (): unit ->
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
  );
  advance_pc = (fun (size: int): unit ->
    let (+) = Stdint.Uint16.(+) in
    let size = Stdint.Uint16.of_int size in
    memory.registers.pc := !(memory.registers.pc) + size
  );
  daa = (fun () ->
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
  );
}
