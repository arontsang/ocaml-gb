let reg_load(memory: Memory.t)(source: Registers.address)(destination: Registers.address): unit =
  let destination = Memory.address_from_register destination in
  let source = Memory.address_from_register source in
  Operations.load_byte memory destination source;
  Operations.advance_pc memory 1

let fetch_execute (memory: Memory.t): unit =
  let pc = memory.registers.pc in
  let op = Memory.read_byte memory (Memory.address_from_word !pc) in
  let op = Stdint.Uint8.to_int op in
  match (op) with
  | 0x00 ->
    Operations.advance_pc memory 1
  | 0x20 ->
    let flag = Registers.get_flag memory.registers Registers.Zero in
    if Bool.not flag then
      (* Operations.advance_pc memory 1; *)
      Operations.jump_relative memory
    else
      Operations.advance_pc memory 2;
  | 0x30 ->
    let flag = Registers.get_flag memory.registers Registers.Carry in
    if Bool.not flag then
      (* Operations.advance_pc memory 1; *)
      Operations.jump_relative memory
    else
      Operations.advance_pc memory 2;


  | 0x03 -> (* inc bc *)
    Operations.increment_word memory Registers.register_bc;
    Operations.advance_pc memory 1;
  | 0x13 -> (* inc de *)
    Operations.increment_word memory (Registers.register_de);
    Operations.advance_pc memory 1;
  | 0x23 -> (* inc hl *)
    Operations.increment_word memory (Registers.register_hl);
    Operations.advance_pc memory 1;
  | 0x33 -> (* inc sp *)
    Operations.increment_word memory (Registers.register_sp);
    Operations.advance_pc memory 1;
  | 0x0B -> (* inc bc *)
    Operations.decrement_word memory (Registers.register_bc);
    Operations.advance_pc memory 1;
  | 0x1B -> (* inc de *)
    Operations.decrement_word memory (Registers.register_de);
    Operations.advance_pc memory 1;
  | 0x2B -> (* inc hl *)
    Operations.decrement_word memory (Registers.register_hl);
    Operations.advance_pc memory 1;
  | 0x3B -> (* inc sp *)
    Operations.decrement_word memory (Registers.register_sp);
    Operations.advance_pc memory 1;

  | 0x0C -> (* inc sp *)
    Operations.increment_byte memory (Registers.register_c);
    Operations.advance_pc memory 1;
  | 0x0D -> (* inc sp *)
    Operations.decrement_byte memory (Registers.register_c);
    Operations.advance_pc memory 1;
  | 0x1C -> (* inc sp *)
    Operations.increment_byte memory (Registers.register_e);
    Operations.advance_pc memory 1;
  | 0x1D -> (* inc sp *)
    Operations.decrement_byte memory (Registers.register_e);
    Operations.advance_pc memory 1;
  | 0x2C -> (* inc sp *)
    Operations.increment_byte memory (Registers.register_l);
    Operations.advance_pc memory 1;
  | 0x2D -> (* inc sp *)
    Operations.decrement_byte memory (Registers.register_l);
    Operations.advance_pc memory 1;
  | 0x3C -> (* inc sp *)
    Operations.increment_byte memory (Registers.register_a);
    Operations.advance_pc memory 1;
  | 0x3D -> (* inc sp *)
    Operations.decrement_byte memory (Registers.register_a);
    Operations.advance_pc memory 1;


  | 0x04 -> (* inc b *)
    Operations.increment_byte memory Registers.register_b;
    Operations.advance_pc memory 1;
  | 0x14 -> (* inc d *)
    Operations.increment_byte memory Registers.register_d;
    Operations.advance_pc memory 1;
  | 0x24 -> (* inc h *)
    Operations.increment_byte memory Registers.register_h;
    Operations.advance_pc memory 1;
  | 0x34 -> (* inc (hl) *)
    let address = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let address = Memory.address_from_word address in
    let value = Memory.read_byte memory address in
    let value = Stdint.Uint8.add value Stdint.Uint8.one in
    Memory.write_byte memory address value;
    Operations.advance_pc memory 1;
  | 0x05 -> (* dec bc *)
    Operations.decrement_byte memory Registers.register_b;
    Operations.advance_pc memory 1;
  | 0x15 -> (* dec d *)
    Operations.decrement_byte memory Registers.register_d;
    Operations.advance_pc memory 1;
  | 0x25 -> (* dec h *)
    Operations.decrement_byte memory Registers.register_h;
    Operations.advance_pc memory 1;
  | 0x35 -> (* dec (hl) *)
    let address = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let address = Memory.address_from_word address in
    let value = Memory.read_byte memory address in
    let value = Stdint.Uint8.sub value Stdint.Uint8.one in
    Memory.write_byte memory address value;
    Operations.advance_pc memory 1;



  | 0x07 -> (* rlca *)
    Operations.rotate_left_carry memory Registers.register_a;
    Operations.advance_pc memory 1;
  | 0x17 -> (* rla *)
    Operations.rotate_left memory Registers.register_a;
    Operations.advance_pc memory 1;
  | 0x27 -> (* DAA  https://blog.ollien.com/posts/gb-daa/ *)
    Operations.daa memory;
    Operations.advance_pc memory 1;
  | 0x37 -> (* SCF  https://blog.ollien.com/posts/gb-daa/ *)
    let flags = Memory.read_byte memory (Memory.address_from_register Registers.register_flags) in
    let flags = Stdint.Uint8.logand flags (Stdint.Uint8.of_int 0x80) in
    let flags = Stdint.Uint8.logor  flags (Stdint.Uint8.of_int 0x10) in
    Memory.write_byte memory (Memory.address_from_register Registers.register_flags) flags;
    Operations.advance_pc memory 1;
  | 0x0F -> (* rrca *)
    Operations.rotate_right_carry memory Registers.register_a;
    Operations.advance_pc memory 1;
  | 0x1F -> (* rra *)
    Operations.rotate_right memory Registers.register_a;
    Operations.advance_pc memory 1;
  | 0x2F -> (* cpl *)
    let value = Memory.read_byte memory (Memory.address_from_register Registers.register_a) in
    let value = Stdint.Uint8.lognot value in
    Memory.write_byte memory (Memory.address_from_register Registers.register_a) value;
    Operations.advance_pc memory 1;
  | 0x3F -> (* CCF *)
    let flags = Memory.read_byte memory (Memory.address_from_register Registers.register_flags) in
    let flags = Stdint.Uint8.logxor flags (Registers.flag_mask Registers.Carry) in
    Memory.write_byte memory (Memory.address_from_register Registers.register_flags) flags;
    Operations.advance_pc memory 1
  | 0x01 -> (* ld bc, imm16 *)
    let value = Operations.read_word_from_program memory in
    let destination = Memory.address_from_register Registers.register_bc in
    Memory.write_word memory destination value;
    Operations.advance_pc memory 2;
  | 0x11 -> (* ld de, imm16 *)
    let value = Operations.read_word_from_program memory in
    let destination = Memory.address_from_register Registers.register_de in
    Memory.write_word memory destination value;
    Operations.advance_pc memory 1;
  | 0x21 -> (* ld hl, imm16 *)
    let value = Operations.read_word_from_program memory in
    let destination = Memory.address_from_register Registers.register_hl in
    Memory.write_word memory destination value;
    Operations.advance_pc memory 1;
  | 0x31 -> (* ld sp, imm16 *)
    let value = Operations.read_word_from_program memory in
    let destination = Memory.address_from_register Registers.register_sp in
    Memory.write_word memory destination value;
    Operations.advance_pc memory 1;
  | 0x02 -> (* ld bc, a *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_bc) in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_a in
    Operations.load_byte memory source destination;
    Operations.advance_pc memory 1;
  | 0x12 -> (* ld de, a *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_de) in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_a in
    Operations.load_word memory source destination;
    Operations.advance_pc memory 1;
  | 0x22 -> (* ld hl+, a *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_a in
    Operations.load_word memory source destination;
    Operations.increment_word memory Registers.register_hl;
    Operations.advance_pc memory 1;
  | 0x32 -> (* ld hl-, a *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_a in
    Operations.load_word memory source destination;
    Operations.decrement_word memory Registers.register_hl;
    Operations.advance_pc memory 1;

  | 0x06 -> (* ld b u8 *)
    let source = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_b in
    Operations.load_word memory source destination;
    Operations.advance_pc memory 2;
  | 0x16 -> (* ld d u8 *)
    let source = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_d in
    Operations.load_word memory source destination;
    Operations.advance_pc memory 2;
  | 0x26 -> (* ld h u8 *)
    let source = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_h in
    Operations.load_word memory source destination;
    Operations.advance_pc memory 2;
  | 0x36 -> (* ld (hl) u8 *)
    let source = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_hl in
    let destination = Memory.read_word memory destination in
    let destination = Memory.address_from_word destination in
    Operations.load_word memory source destination;
    Operations.advance_pc memory 2;



  | 0x08 -> (* load sp *)
    let address = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let address = Memory.address_from_word address in
    Operations.load_word memory address (Memory.address_from_register Registers.register_sp);
    Operations.advance_pc memory 3;
  | 0x18 -> (* jmp relative *)
    Operations.jump_relative memory
  | 0x28 -> (* jmp relative if zero *)
    let flag = Registers.get_flag memory.registers Registers.Zero in
    if flag then
      (* Operations.advance_pc memory 1; *)
      Operations.jump_relative memory
    else
      Operations.advance_pc memory 2;
  | 0x38 -> (* jmp relative if carry *)
    let flag = Registers.get_flag memory.registers Registers.Carry in
    if flag then
      (* Operations.advance_pc memory 1; *)
      Operations.jump_relative memory
    else
      Operations.advance_pc memory 2;

  | 0x0A -> (* ld a, (BC) *)
    let destination = Memory.address_from_register Registers.register_a in
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_bc) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source destination;
    Operations.advance_pc memory 1;
  | 0x1A -> (* ld a, (DE) *)
    let destination = Memory.address_from_register Registers.register_a in
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_de) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source destination;
    Operations.advance_pc memory 1;
  | 0x2A -> (* ld a, (HL+) *)
    let destination = Memory.address_from_register Registers.register_a in
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source destination;
    Operations.increment_word memory Registers.register_hl;
    Operations.advance_pc memory 1;
  | 0x3A -> (* ld a, (HL-) *)
    let destination = Memory.address_from_register Registers.register_a in
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source destination;
    Operations.decrement_word memory Registers.register_hl;
    Operations.advance_pc memory 1;

  | 0x0E -> (* ld C u8 *)
    let destination = Memory.address_from_register Registers.register_c in
    let source =  Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source destination;
    Operations.advance_pc memory 2;
  | 0x1E -> (* ld E u8 *)
    let destination = Memory.address_from_register Registers.register_e in
    let source =  Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source destination;
    Operations.advance_pc memory 2;
  | 0x2E -> (* ld L u8 *)
    let destination = Memory.address_from_register Registers.register_l in
    let source =  Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source destination;
    Operations.advance_pc memory 2;
  | 0x3E -> (* ld A u8 *)
    let destination = Memory.address_from_register Registers.register_a in
    let source =  Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source destination;
    Operations.advance_pc memory 2;


  | 0x09 -> (* add hl bc *)
    let destination = Memory.address_from_register Registers.register_hl in
    let source = Memory.address_from_register Registers.register_bc in
    Operations.add_word memory source destination destination;
    Operations.advance_pc memory 1;
  | 0x19 -> (* add hl de *)
    let destination = Memory.address_from_register Registers.register_hl in
    let source = Memory.address_from_register Registers.register_de in
    Operations.add_word memory source destination destination;
    Operations.advance_pc memory 1;
  | 0x29 -> (* add hl de *)
    let destination = Memory.address_from_register Registers.register_hl in
    let source = Memory.address_from_register Registers.register_hl in
    Operations.add_word memory source destination destination;
    Operations.advance_pc memory 1;
  | 0x39 -> (* add hl de *)
    let destination = Memory.address_from_register Registers.register_hl in
    let source = Memory.address_from_register Registers.register_sp in
    Operations.add_word memory source destination destination;
    Operations.advance_pc memory 1;

  | 0x40 -> (* ld register register *)
    reg_load memory Registers.register_b Registers.register_b
  | 0x41 -> (* ld register register *)
    reg_load memory Registers.register_c Registers.register_b
  | 0x42 -> (* ld register register *)
    reg_load memory Registers.register_d Registers.register_b
  | 0x43 -> (* ld register register *)
    reg_load memory Registers.register_e Registers.register_b
  | 0x44 -> (* ld register register *)
    reg_load memory Registers.register_h Registers.register_b
  | 0x45 -> (* ld register register *)
    reg_load memory Registers.register_l Registers.register_b
  | 0x46 -> (* ld register register *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source (Memory.address_from_register Registers.register_b);
    Operations.advance_pc memory 1;
  | 0x47 -> (* ld register register *)
    reg_load memory Registers.register_a Registers.register_b

  | 0x48 -> (* ld register register *)
    reg_load memory Registers.register_b Registers.register_c
  | 0x49 -> (* ld register register *)
    reg_load memory Registers.register_c Registers.register_c
  | 0x4a -> (* ld register register *)
    reg_load memory Registers.register_d Registers.register_c
  | 0x4b -> (* ld register register *)
    reg_load memory Registers.register_e Registers.register_c
  | 0x4c -> (* ld register register *)
    reg_load memory Registers.register_h Registers.register_c
  | 0x4d -> (* ld register register *)
    reg_load memory Registers.register_l Registers.register_c
  | 0x4e -> (* ld register register *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source (Memory.address_from_register Registers.register_c);
    Operations.advance_pc memory 1;
  | 0x4f -> (* ld register register *)
    reg_load memory Registers.register_a Registers.register_c

  | 0x50 -> (* ld register register *)
    reg_load memory Registers.register_b Registers.register_d
  | 0x51 -> (* ld register register *)
    reg_load memory Registers.register_c Registers.register_d
  | 0x52 -> (* ld register register *)
    reg_load memory Registers.register_d Registers.register_d
  | 0x53 -> (* ld register register *)
    reg_load memory Registers.register_e Registers.register_d
  | 0x54 -> (* ld register register *)
    reg_load memory Registers.register_h Registers.register_d
  | 0x55 -> (* ld register register *)
    reg_load memory Registers.register_l Registers.register_d
  | 0x56 -> (* ld register register *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source (Memory.address_from_register Registers.register_d);
    Operations.advance_pc memory 1;
  | 0x57 -> (* ld register register *)
    reg_load memory Registers.register_a Registers.register_d

  | 0x58 -> (* ld register register *)
    reg_load memory Registers.register_b Registers.register_e
  | 0x59 -> (* ld register register *)
    reg_load memory Registers.register_c Registers.register_e
  | 0x5a -> (* ld register register *)
    reg_load memory Registers.register_d Registers.register_e
  | 0x5b -> (* ld register register *)
    reg_load memory Registers.register_e Registers.register_e
  | 0x5c -> (* ld register register *)
    reg_load memory Registers.register_h Registers.register_e
  | 0x5d -> (* ld register register *)
    reg_load memory Registers.register_l Registers.register_e
  | 0x5e -> (* ld register register *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source (Memory.address_from_register Registers.register_e);
    Operations.advance_pc memory 1;
  | 0x5f -> (* ld register register *)
    reg_load memory Registers.register_a Registers.register_e


  | 0x60 -> (* ld register register *)
    reg_load memory Registers.register_b Registers.register_h
  | 0x61 -> (* ld register register *)
    reg_load memory Registers.register_c Registers.register_h
  | 0x62 -> (* ld register register *)
    reg_load memory Registers.register_d Registers.register_h
  | 0x63 -> (* ld register register *)
    reg_load memory Registers.register_e Registers.register_h
  | 0x64 -> (* ld register register *)
    reg_load memory Registers.register_h Registers.register_h
  | 0x65 -> (* ld register register *)
    reg_load memory Registers.register_l Registers.register_h
  | 0x66 -> (* ld register register *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source (Memory.address_from_register Registers.register_h);
    Operations.advance_pc memory 1;
  | 0x67 -> (* ld register register *)
    reg_load memory Registers.register_a Registers.register_h

  | 0x68 -> (* ld register register *)
    reg_load memory Registers.register_b Registers.register_l
  | 0x69 -> (* ld register register *)
    reg_load memory Registers.register_c Registers.register_l
  | 0x6a -> (* ld register register *)
    reg_load memory Registers.register_d Registers.register_l
  | 0x6b -> (* ld register register *)
    reg_load memory Registers.register_e Registers.register_l
  | 0x6c -> (* ld register register *)
    reg_load memory Registers.register_h Registers.register_l
  | 0x6d -> (* ld register register *)
    reg_load memory Registers.register_l Registers.register_l
  | 0x6e -> (* ld register register *)
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_hl) in
    let source = Memory.address_from_word source in
    Operations.load_byte memory source (Memory.address_from_register Registers.register_l);
    Operations.advance_pc memory 1;
  | 0x6f -> (* ld register register *)
    reg_load memory Registers.register_a Registers.register_l

  | _ -> raise (Failure "Unrecognized instruction")
