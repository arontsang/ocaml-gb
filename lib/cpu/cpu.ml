

type t = {
  stack_pointer: Stdint.uint16;
  program_counter: Stdint.uint16;
}

let fetch (state: t)(bus: Memory.t): OpCodes.t =
  let pc = state.program_counter in
  let addr = Memory.address_from_word pc in
  let opcode = Memory.read_word bus addr in
  OpCodes.from_word opcode pc
