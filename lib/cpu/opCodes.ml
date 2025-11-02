
type t =
  | NoOperation
  | Load of (Memory.address * Memory.address)

let (+) = Stdint.Uint16.(+)

let from_word (word : Stdint.uint16)(memory: Memory.t)(pc: Stdint.uint16) : t =
  let lower = Stdint.Uint16.to_int (Stdint.Uint16.logand word (Stdint.Uint16.of_int 0x00FF)) in
  let _upper = Stdint.Uint16.to_int (Stdint.Uint16.shift_right word 8) in
  match (lower) with
  | 0x00 -> NoOperation
  | 0x01 ->
    let source = pc + Stdint.Uint16.one in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_bc in
    Load (source, destination)
  | 0x02 ->
    let source = Memory.read_word memory (Memory.address_from_register Registers.register_bc) in
    let source = Memory.address_from_word source in
    let destination = Memory.address_from_register Registers.register_a in
    Load (source, destination)
  | 0x0A ->
    let source = Memory.address_from_register Registers.register_a in
    let destination = Memory.read_word memory (Memory.address_from_register Registers.register_bc) in
    let destination = Memory.address_from_word destination in
    Load (source, destination)
  | _ -> raise (Failure "Unrecognized instruction")
