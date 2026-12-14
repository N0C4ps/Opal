type artifact = Llvm_ir of string | Object_file of string
type t = { name : string; emit : Opal_ir.module_ -> (artifact, string) result }
