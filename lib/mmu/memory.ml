(* type t = {
  registers: Register.t;
}

type memory_address = {
  t: uint16;
}


type address =
  | memory_address
  | Registers.address

let write_byte t ~memory: t ~addr: address ~value: int: uint8 =
  match addr with
  | #Registers.address as reg_addr ->
    Registers.write_byte memory.registers ~addr: reg_addr ~value *)
