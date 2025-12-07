
type t = {
  fetch_execute: unit -> unit
}

let make(memory: Memory.t) =
  let ops = Operations.make memory in
  let reg_load = (fun (source: Registers.address) (destination: Registers.address): unit ->
    let destination = Memory.address_from_register destination in
    let source = Memory.address_from_register source in
    ops.load_byte destination source;
    ops.advance_pc 1
  ) in

  {
    fetch_execute = fun (): unit ->
      let pc = memory.registers.pc in
      let op = memory.read_byte (Memory.address_from_word !pc) in
      let op = Stdint.Uint8.to_int op in
      match (op) with
      | 0x00 ->
        ops.advance_pc 1
      | 0x20 ->
        let flag = Registers.get_flag memory.registers Registers.Zero in
        if Bool.not flag then
          (* ops.advance_pc  1; *)
          ops.jump_relative()
        else
          ops.advance_pc  2;
      | 0x30 ->
        let flag = Registers.get_flag memory.registers Registers.Carry in
        if Bool.not flag then
          (* ops.advance_pc  1; *)
          ops.jump_relative()
        else
          ops.advance_pc  2;


      | 0x03 -> (* inc bc *)
        ops.increment_word  Registers.register_bc;
        ops.advance_pc  1;
      | 0x13 -> (* inc de *)
        ops.increment_word  (Registers.register_de);
        ops.advance_pc  1;
      | 0x23 -> (* inc hl *)
        ops.increment_word  (Registers.register_hl);
        ops.advance_pc  1;
      | 0x33 -> (* inc sp *)
        ops.increment_word  (Registers.register_sp);
        ops.advance_pc  1;
      | 0x0B -> (* inc bc *)
        ops.decrement_word  (Registers.register_bc);
        ops.advance_pc  1;
      | 0x1B -> (* inc de *)
        ops.decrement_word  (Registers.register_de);
        ops.advance_pc  1;
      | 0x2B -> (* inc hl *)
        ops.decrement_word  (Registers.register_hl);
        ops.advance_pc  1;
      | 0x3B -> (* inc sp *)
        ops.decrement_word  (Registers.register_sp);
        ops.advance_pc  1;

      | 0x0C -> (* inc sp *)
        ops.increment_byte  (Registers.register_c);
        ops.advance_pc  1;
      | 0x0D -> (* inc sp *)
        ops.decrement_byte  (Registers.register_c);
        ops.advance_pc  1;
      | 0x1C -> (* inc sp *)
        ops.increment_byte  (Registers.register_e);
        ops.advance_pc  1;
      | 0x1D -> (* inc sp *)
        ops.decrement_byte  (Registers.register_e);
        ops.advance_pc  1;
      | 0x2C -> (* inc sp *)
        ops.increment_byte  (Registers.register_l);
        ops.advance_pc  1;
      | 0x2D -> (* inc sp *)
        ops.decrement_byte  (Registers.register_l);
        ops.advance_pc  1;
      | 0x3C -> (* inc sp *)
        ops.increment_byte  (Registers.register_a);
        ops.advance_pc  1;
      | 0x3D -> (* inc sp *)
        ops.decrement_byte  (Registers.register_a);
        ops.advance_pc  1;


      | 0x04 -> (* inc b *)
        ops.increment_byte  Registers.register_b;
        ops.advance_pc  1;
      | 0x14 -> (* inc d *)
        ops.increment_byte  Registers.register_d;
        ops.advance_pc  1;
      | 0x24 -> (* inc h *)
        ops.increment_byte  Registers.register_h;
        ops.advance_pc  1;
      | 0x34 -> (* inc (hl) *)
        let address = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let address = Memory.address_from_word address in
        let value = memory.read_byte address in
        let value = Stdint.Uint8.add value Stdint.Uint8.one in
        memory.write_byte address value;
        ops.advance_pc  1;
      | 0x05 -> (* dec bc *)
        ops.decrement_byte  Registers.register_b;
        ops.advance_pc  1;
      | 0x15 -> (* dec d *)
        ops.decrement_byte  Registers.register_d;
        ops.advance_pc  1;
      | 0x25 -> (* dec h *)
        ops.decrement_byte  Registers.register_h;
        ops.advance_pc  1;
      | 0x35 -> (* dec (hl) *)
        let address = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let address = Memory.address_from_word address in
        let value = memory.read_byte address in
        let value = Stdint.Uint8.sub value Stdint.Uint8.one in
        memory.write_byte address value;
        ops.advance_pc  1;



      | 0x07 -> (* rlca *)
        ops.rotate_left_carry  Registers.register_a;
        ops.advance_pc  1;
      | 0x17 -> (* rla *)
        ops.rotate_left  Registers.register_a;
        ops.advance_pc  1;
      | 0x27 -> (* DAA  https://blog.ollien.com/posts/gb-daa/ *)
        ops.daa();
        ops.advance_pc  1;
      | 0x37 -> (* SCF  https://blog.ollien.com/posts/gb-daa/ *)
        let flags = memory.read_byte (Memory.address_from_register Registers.register_flags) in
        let flags = Stdint.Uint8.logand flags (Stdint.Uint8.of_int 0x80) in
        let flags = Stdint.Uint8.logor  flags (Stdint.Uint8.of_int 0x10) in
        memory.write_byte (Memory.address_from_register Registers.register_flags) flags;
        ops.advance_pc  1;
      | 0x0F -> (* rrca *)
        ops.rotate_right_carry  Registers.register_a;
        ops.advance_pc  1;
      | 0x1F -> (* rra *)
        ops.rotate_right  Registers.register_a;
        ops.advance_pc  1;
      | 0x2F -> (* cpl *)
        let value = memory.read_byte (Memory.address_from_register Registers.register_a) in
        let value = Stdint.Uint8.lognot value in
        memory.write_byte (Memory.address_from_register Registers.register_a) value;
        ops.advance_pc  1;
      | 0x3F -> (* CCF *)
        let flags = memory.read_byte (Memory.address_from_register Registers.register_flags) in
        let flags = Stdint.Uint8.logxor flags (Registers.flag_mask Registers.Carry) in
        memory.write_byte (Memory.address_from_register Registers.register_flags) flags;
        ops.advance_pc  1
      | 0x01 -> (* ld bc, imm16 *)
        let value = ops.read_word_from_program() in
        let destination = Memory.address_from_register Registers.register_bc in
        memory.write_word destination value;
        ops.advance_pc  2;
      | 0x11 -> (* ld de, imm16 *)
        let value = ops.read_word_from_program() in
        let destination = Memory.address_from_register Registers.register_de in
        memory.write_word destination value;
        ops.advance_pc  1;
      | 0x21 -> (* ld hl, imm16 *)
        let value = ops.read_word_from_program() in
        let destination = Memory.address_from_register Registers.register_hl in
        memory.write_word destination value;
        ops.advance_pc  1;
      | 0x31 -> (* ld sp, imm16 *)
        let value = ops.read_word_from_program() in
        let destination = Memory.address_from_register Registers.register_sp in
        memory.write_word destination value;
        ops.advance_pc  1;
      | 0x02 -> (* ld bc, a *)
        let source = memory.read_word (Memory.address_from_register Registers.register_bc) in
        let source = Memory.address_from_word source in
        let destination = Memory.address_from_register Registers.register_a in
        ops.load_byte  source destination;
        ops.advance_pc  1;
      | 0x12 -> (* ld de, a *)
        let source = memory.read_word (Memory.address_from_register Registers.register_de) in
        let source = Memory.address_from_word source in
        let destination = Memory.address_from_register Registers.register_a in
        ops.load_word  source destination;
        ops.advance_pc  1;
      | 0x22 -> (* ld hl+, a *)
        let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let source = Memory.address_from_word source in
        let destination = Memory.address_from_register Registers.register_a in
        ops.load_word  source destination;
        ops.increment_word  Registers.register_hl;
        ops.advance_pc  1;
      | 0x32 -> (* ld hl-, a *)
        let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let source = Memory.address_from_word source in
        let destination = Memory.address_from_register Registers.register_a in
        ops.load_word  source destination;
        ops.decrement_word  Registers.register_hl;
        ops.advance_pc  1;

      | 0x06 -> (* ld b u8 *)
        let source = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
        let source = Memory.address_from_word source in
        let destination = Memory.address_from_register Registers.register_b in
        ops.load_word  source destination;
        ops.advance_pc  2;
      | 0x16 -> (* ld d u8 *)
        let source = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
        let source = Memory.address_from_word source in
        let destination = Memory.address_from_register Registers.register_d in
        ops.load_word  source destination;
        ops.advance_pc  2;
      | 0x26 -> (* ld h u8 *)
        let source = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
        let source = Memory.address_from_word source in
        let destination = Memory.address_from_register Registers.register_h in
        ops.load_word  source destination;
        ops.advance_pc  2;
      | 0x36 -> (* ld (hl) u8 *)
        let source = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
        let source = Memory.address_from_word source in
        let destination = Memory.address_from_register Registers.register_hl in
        let destination = memory.read_word destination in
        let destination = Memory.address_from_word destination in
        ops.load_word  source destination;
        ops.advance_pc  2;



      | 0x08 -> (* load sp *)
        let address = Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
        let address = Memory.address_from_word address in
        ops.load_word  address (Memory.address_from_register Registers.register_sp);
        ops.advance_pc  3;
      | 0x18 -> (* jmp relative *)
        ops.jump_relative()
      | 0x28 -> (* jmp relative if zero *)
        let flag = Registers.get_flag memory.registers Registers.Zero in
        if flag then
          (* ops.advance_pc  1; *)
          ops.jump_relative()
        else
          ops.advance_pc  2;
      | 0x38 -> (* jmp relative if carry *)
        let flag = Registers.get_flag memory.registers Registers.Carry in
        if flag then
          (* ops.advance_pc  1; *)
          ops.jump_relative()
        else
          ops.advance_pc  2;

      | 0x0A -> (* ld a, (BC) *)
        let destination = Memory.address_from_register Registers.register_a in
        let source = memory.read_word (Memory.address_from_register Registers.register_bc) in
        let source = Memory.address_from_word source in
        ops.load_byte  source destination;
        ops.advance_pc  1;
      | 0x1A -> (* ld a, (DE) *)
        let destination = Memory.address_from_register Registers.register_a in
        let source = memory.read_word (Memory.address_from_register Registers.register_de) in
        let source = Memory.address_from_word source in
        ops.load_byte  source destination;
        ops.advance_pc  1;
      | 0x2A -> (* ld a, (HL+) *)
        let destination = Memory.address_from_register Registers.register_a in
        let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let source = Memory.address_from_word source in
        ops.load_byte  source destination;
        ops.increment_word  Registers.register_hl;
        ops.advance_pc  1;
      | 0x3A -> (* ld a, (HL-) *)
        let destination = Memory.address_from_register Registers.register_a in
        let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let source = Memory.address_from_word source in
        ops.load_byte  source destination;
        ops.decrement_word  Registers.register_hl;
        ops.advance_pc  1;

      | 0x0E -> (* ld C u8 *)
        let destination = Memory.address_from_register Registers.register_c in
        let source =  Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
        let source = Memory.address_from_word source in
        ops.load_byte  source destination;
        ops.advance_pc  2;
      | 0x1E -> (* ld E u8 *)
        let destination = Memory.address_from_register Registers.register_e in
        let source =  Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
        let source = Memory.address_from_word source in
        ops.load_byte  source destination;
        ops.advance_pc  2;
      | 0x2E -> (* ld L u8 *)
        let destination = Memory.address_from_register Registers.register_l in
        let source =  Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
        let source = Memory.address_from_word source in
        ops.load_byte  source destination;
        ops.advance_pc  2;
      | 0x3E -> (* ld A u8 *)
        let destination = Memory.address_from_register Registers.register_a in
        let source =  Stdint.Uint16.add !(memory.registers.pc) Stdint.Uint16.one in
        let source = Memory.address_from_word source in
        ops.load_byte  source destination;
        ops.advance_pc  2;


      | 0x09 -> (* add hl bc *)
        let destination = Memory.address_from_register Registers.register_hl in
        let source = Memory.address_from_register Registers.register_bc in
        ops.add_word  source destination destination;
        ops.advance_pc  1;
      | 0x19 -> (* add hl de *)
        let destination = Memory.address_from_register Registers.register_hl in
        let source = Memory.address_from_register Registers.register_de in
        ops.add_word  source destination destination;
        ops.advance_pc  1;
      | 0x29 -> (* add hl de *)
        let destination = Memory.address_from_register Registers.register_hl in
        let source = Memory.address_from_register Registers.register_hl in
        ops.add_word  source destination destination;
        ops.advance_pc  1;
      | 0x39 -> (* add hl de *)
        let destination = Memory.address_from_register Registers.register_hl in
        let source = Memory.address_from_register Registers.register_sp in
        ops.add_word  source destination destination;
        ops.advance_pc  1;

      | 0x40 -> (* ld register register *)
        reg_load Registers.register_b Registers.register_b
      | 0x41 -> (* ld register register *)
        reg_load Registers.register_c Registers.register_b
      | 0x42 -> (* ld register register *)
        reg_load Registers.register_d Registers.register_b
      | 0x43 -> (* ld register register *)
        reg_load Registers.register_e Registers.register_b
      | 0x44 -> (* ld register register *)
        reg_load Registers.register_h Registers.register_b
      | 0x45 -> (* ld register register *)
        reg_load Registers.register_l Registers.register_b
      | 0x46 -> (* ld register register *)
        let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let source = Memory.address_from_word source in
        ops.load_byte  source (Memory.address_from_register Registers.register_b);
        ops.advance_pc  1;
      | 0x47 -> (* ld register register *)
        reg_load Registers.register_a Registers.register_b

      | 0x48 -> (* ld register register *)
        reg_load Registers.register_b Registers.register_c
      | 0x49 -> (* ld register register *)
        reg_load Registers.register_c Registers.register_c
      | 0x4a -> (* ld register register *)
        reg_load Registers.register_d Registers.register_c
      | 0x4b -> (* ld register register *)
        reg_load Registers.register_e Registers.register_c
      | 0x4c -> (* ld register register *)
        reg_load Registers.register_h Registers.register_c
      | 0x4d -> (* ld register register *)
        reg_load Registers.register_l Registers.register_c
      | 0x4e -> (* ld register register *)
        let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let source = Memory.address_from_word source in
        ops.load_byte  source (Memory.address_from_register Registers.register_c);
        ops.advance_pc  1;
      | 0x4f -> (* ld register register *)
        reg_load Registers.register_a Registers.register_c

      | 0x50 -> (* ld register register *)
        reg_load Registers.register_b Registers.register_d
      | 0x51 -> (* ld register register *)
        reg_load Registers.register_c Registers.register_d
      | 0x52 -> (* ld register register *)
        reg_load Registers.register_d Registers.register_d
      | 0x53 -> (* ld register register *)
        reg_load Registers.register_e Registers.register_d
      | 0x54 -> (* ld register register *)
        reg_load Registers.register_h Registers.register_d
      | 0x55 -> (* ld register register *)
        reg_load Registers.register_l Registers.register_d
      | 0x56 -> (* ld register register *)
        let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let source = Memory.address_from_word source in
        ops.load_byte  source (Memory.address_from_register Registers.register_d);
        ops.advance_pc  1;
      | 0x57 -> (* ld register register *)
        reg_load Registers.register_a Registers.register_d

      | 0x58 -> (* ld register register *)
        reg_load Registers.register_b Registers.register_e
      | 0x59 -> (* ld register register *)
        reg_load Registers.register_c Registers.register_e
      | 0x5a -> (* ld register register *)
        reg_load Registers.register_d Registers.register_e
      | 0x5b -> (* ld register register *)
        reg_load Registers.register_e Registers.register_e
      | 0x5c -> (* ld register register *)
        reg_load Registers.register_h Registers.register_e
      | 0x5d -> (* ld register register *)
        reg_load Registers.register_l Registers.register_e
      | 0x5e -> (* ld register register *)
        let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
        let source = Memory.address_from_word source in
        ops.load_byte  source (Memory.address_from_register Registers.register_e);
        ops.advance_pc  1;
      | 0x5f -> (* ld register register *)
        reg_load Registers.register_a Registers.register_e


            | 0x60 -> (* ld register register *)
              reg_load Registers.register_b Registers.register_h
            | 0x61 -> (* ld register register *)
              reg_load Registers.register_c Registers.register_h
            | 0x62 -> (* ld register register *)
              reg_load Registers.register_d Registers.register_h
            | 0x63 -> (* ld register register *)
              reg_load Registers.register_e Registers.register_h
            | 0x64 -> (* ld register register *)
              reg_load Registers.register_h Registers.register_h
            | 0x65 -> (* ld register register *)
              reg_load Registers.register_l Registers.register_h
            | 0x66 -> (* ld register register *)
              let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let source = Memory.address_from_word source in
              ops.load_byte  source (Memory.address_from_register Registers.register_h);
              ops.advance_pc  1;
            | 0x67 -> (* ld register register *)
              reg_load Registers.register_a Registers.register_h

            | 0x68 -> (* ld register register *)
              reg_load Registers.register_b Registers.register_l
            | 0x69 -> (* ld register register *)
              reg_load Registers.register_c Registers.register_l
            | 0x6a -> (* ld register register *)
              reg_load Registers.register_d Registers.register_l
            | 0x6b -> (* ld register register *)
              reg_load Registers.register_e Registers.register_l
            | 0x6c -> (* ld register register *)
              reg_load Registers.register_h Registers.register_l
            | 0x6d -> (* ld register register *)
              reg_load Registers.register_l Registers.register_l
            | 0x6e -> (* ld register register *)
              let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let source = Memory.address_from_word source in
              ops.load_byte  source (Memory.address_from_register Registers.register_l);
              ops.advance_pc  1;
            | 0x6f -> (* ld register register *)
              reg_load Registers.register_a Registers.register_l



            | 0x70 ->
              let source_address = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let value = memory.read_byte (Memory.address_from_word source_address) in
              let dst = Memory.address_from_register Registers.register_b in
              memory.write_byte dst value
            | 0x71 ->
              let source_address = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let value = memory.read_byte (Memory.address_from_word source_address) in
              let dst = Memory.address_from_register Registers.register_c in
              memory.write_byte dst value
            | 0x72 ->
              let source_address = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let value = memory.read_byte (Memory.address_from_word source_address) in
              let dst = Memory.address_from_register Registers.register_d in
              memory.write_byte dst value
            | 0x73 ->
              let source_address = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let value = memory.read_byte (Memory.address_from_word source_address) in
              let dst = Memory.address_from_register Registers.register_e in
              memory.write_byte dst value
            | 0x74 ->
              let source_address = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let value = memory.read_byte (Memory.address_from_word source_address) in
              let dst = Memory.address_from_register Registers.register_h in
              memory.write_byte dst value
            | 0x75 ->
              let source_address = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let value = memory.read_byte (Memory.address_from_word source_address) in
              let dst = Memory.address_from_register Registers.register_l in
              memory.write_byte dst value
            | 0x77 ->
              let source_address = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let value = memory.read_byte (Memory.address_from_word source_address) in
              let dst = Memory.address_from_register Registers.register_a in
              memory.write_byte dst value

            | 0x78 -> (* ld register register *)
              reg_load Registers.register_b Registers.register_a
            | 0x79 -> (* ld register register *)
              reg_load Registers.register_c Registers.register_a
            | 0x7a -> (* ld register register *)
              reg_load Registers.register_d Registers.register_a
            | 0x7b -> (* ld register register *)
              reg_load Registers.register_e Registers.register_a
            | 0x7c -> (* ld register register *)
              reg_load Registers.register_h Registers.register_a
            | 0x7d -> (* ld register register *)
              reg_load Registers.register_l Registers.register_a
            | 0x7e -> (* ld register register *)
              let source = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let source = Memory.address_from_word source in
              ops.load_byte  source (Memory.address_from_register Registers.register_a);
              ops.advance_pc  1;
            | 0x7f -> (* ld register register *)
              reg_load Registers.register_a Registers.register_a



            | 0x80 ->
              let src = Memory.address_from_register Registers.register_b in
              let dst = Memory.address_from_register Registers.register_a in
              ops.add_byte src dst dst
            | 0x81 ->
              let src = Memory.address_from_register Registers.register_c in
              let dst = Memory.address_from_register Registers.register_a in
              ops.add_byte src dst dst
            | 0x82 ->
              let src = Memory.address_from_register Registers.register_d in
              let dst = Memory.address_from_register Registers.register_a in
              ops.add_byte src dst dst
            | 0x83 ->
              let src = Memory.address_from_register Registers.register_e in
              let dst = Memory.address_from_register Registers.register_a in
              ops.add_byte src dst dst
            | 0x84 ->
              let src = Memory.address_from_register Registers.register_h in
              let dst = Memory.address_from_register Registers.register_a in
              ops.add_byte src dst dst
            | 0x85 ->
              let src = Memory.address_from_register Registers.register_l in
              let dst = Memory.address_from_register Registers.register_a in
              ops.add_byte src dst dst
            | 0x86 ->
              let src_address = Memory.address_from_register Registers.register_hl in
              let src = Memory.address_from_word (memory.read_word src_address) in
              let dst = Memory.address_from_register Registers.register_a in
              ops.add_byte src dst dst
            | 0x87 ->
              let src = Memory.address_from_register Registers.register_a in
              let dst = Memory.address_from_register Registers.register_a in
              ops.add_byte src dst dst
            | 0x88 ->
              let target = Registers.register_b in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.adc_to_a left
            | 0x89 ->
              let target = Registers.register_c in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.adc_to_a left
            | 0x8A ->
              let target = Registers.register_d in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.adc_to_a left
            | 0x8B ->
              let target = Registers.register_e in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.adc_to_a left
            | 0x8C ->
              let target = Registers.register_h in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.adc_to_a left
            | 0x8D ->
              let target = Registers.register_l in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.adc_to_a left
            | 0x8E ->
              let src = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let src = Memory.address_from_word src in
              let left = memory.read_byte src in
              ops.adc_to_a left
            | 0x8F ->
              let target = Registers.register_a in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.adc_to_a left


            | 0x90 ->
              let src = Memory.address_from_register Registers.register_b in
              let dst = Memory.address_from_register Registers.register_a in
              ops.sub_byte src dst dst
            | 0x91 ->
              let src = Memory.address_from_register Registers.register_c in
              let dst = Memory.address_from_register Registers.register_a in
              ops.sub_byte src dst dst
            | 0x92 ->
              let src = Memory.address_from_register Registers.register_d in
              let dst = Memory.address_from_register Registers.register_a in
              ops.sub_byte src dst dst
            | 0x93 ->
              let src = Memory.address_from_register Registers.register_e in
              let dst = Memory.address_from_register Registers.register_a in
              ops.sub_byte src dst dst
            | 0x94 ->
              let src = Memory.address_from_register Registers.register_h in
              let dst = Memory.address_from_register Registers.register_a in
              ops.sub_byte src dst dst
            | 0x95 ->
              let src = Memory.address_from_register Registers.register_l in
              let dst = Memory.address_from_register Registers.register_a in
              ops.sub_byte src dst dst
            | 0x96 ->
              let src_address = Memory.address_from_register Registers.register_hl in
              let src = Memory.address_from_word (memory.read_word src_address) in
              let dst = Memory.address_from_register Registers.register_a in
              ops.sub_byte src dst dst
            | 0x97 ->
              let src = Memory.address_from_register Registers.register_a in
              let dst = Memory.address_from_register Registers.register_a in
              ops.sub_byte src dst dst
            | 0x98 ->
              let target = Registers.register_b in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.sbc_to_a left
            | 0x99 ->
              let target = Registers.register_c in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.sbc_to_a left
            | 0x9A ->
              let target = Registers.register_d in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.sbc_to_a left
            | 0x9B ->
              let target = Registers.register_e in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.sbc_to_a left
            | 0x9C ->
              let target = Registers.register_h in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.sbc_to_a left
            | 0x9D ->
              let target = Registers.register_l in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.sbc_to_a left
            | 0x9E ->
              let src = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let src = Memory.address_from_word src in
              let left = memory.read_byte src in
              ops.sbc_to_a left
            | 0x9F ->
              let target = Registers.register_a in
              let left = memory.read_byte (Memory.address_from_register target) in
              ops.sbc_to_a left


            | 0xA0 ->
              let src = Memory.address_from_register Registers.register_b in
              let src = memory.read_byte src in
              ops.and_to_a src
            | 0xA1 ->
              let src = Memory.address_from_register Registers.register_c in
              let src = memory.read_byte src in
              ops.and_to_a src
            | 0xA2 ->
              let src = Memory.address_from_register Registers.register_d in
              let src = memory.read_byte src in
              ops.and_to_a src
            | 0xA3 ->
              let src = Memory.address_from_register Registers.register_e in
              let src = memory.read_byte src in
              ops.and_to_a src
            | 0xA4 ->
              let src = Memory.address_from_register Registers.register_h in
              let src = memory.read_byte src in
              ops.and_to_a src
            | 0xA5 ->
              let src = Memory.address_from_register Registers.register_l in
              let src = memory.read_byte src in
              ops.and_to_a src
            | 0xA6 ->
              let src = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let src = Memory.address_from_word src in
              let left = memory.read_byte src in
              ops.and_to_a left
            | 0xA7 ->
              let src = Memory.address_from_register Registers.register_a in
              let src = memory.read_byte src in
              ops.and_to_a src

            | 0xA8 ->
              let src = Memory.address_from_register Registers.register_b in
              let src = memory.read_byte src in
              ops.xor_to_a src
            | 0xA9 ->
              let src = Memory.address_from_register Registers.register_c in
              let src = memory.read_byte src in
              ops.xor_to_a src
            | 0xAA ->
              let src = Memory.address_from_register Registers.register_d in
              let src = memory.read_byte src in
              ops.xor_to_a src
            | 0xAB ->
              let src = Memory.address_from_register Registers.register_e in
              let src = memory.read_byte src in
              ops.xor_to_a src
            | 0xAC ->
              let src = Memory.address_from_register Registers.register_h in
              let src = memory.read_byte src in
              ops.xor_to_a src
            | 0xAD ->
              let src = Memory.address_from_register Registers.register_l in
              let src = memory.read_byte src in
              ops.xor_to_a src
            | 0xAE ->
              let src = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let src = Memory.address_from_word src in
              let left = memory.read_byte src in
              ops.xor_to_a left
            | 0xAF ->
              let src = Memory.address_from_register Registers.register_a in
              let src = memory.read_byte src in
              ops.xor_to_a src


            | 0xB0 ->
              let src = Memory.address_from_register Registers.register_b in
              let src = memory.read_byte src in
              ops.or_to_a src
            | 0xB1 ->
              let src = Memory.address_from_register Registers.register_c in
              let src = memory.read_byte src in
              ops.or_to_a src
            | 0xB2 ->
              let src = Memory.address_from_register Registers.register_d in
              let src = memory.read_byte src in
              ops.or_to_a src
            | 0xB3 ->
              let src = Memory.address_from_register Registers.register_e in
              let src = memory.read_byte src in
              ops.or_to_a src
            | 0xB4 ->
              let src = Memory.address_from_register Registers.register_h in
              let src = memory.read_byte src in
              ops.or_to_a src
            | 0xB5 ->
              let src = Memory.address_from_register Registers.register_l in
              let src = memory.read_byte src in
              ops.or_to_a src
            | 0xB6 ->
              let src = memory.read_word (Memory.address_from_register Registers.register_hl) in
              let src = Memory.address_from_word src in
              let left = memory.read_byte src in
              ops.or_to_a left
            | 0xB7 ->
              let src = Memory.address_from_register Registers.register_a in
              let src = memory.read_byte src in
              ops.or_to_a src
      | _ -> raise (Failure "Unrecognized instruction")
  }
