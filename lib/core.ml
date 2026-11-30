type variable =
{
  name: string;
  body: expr;
}
and float_expr =
  | Const of float
  | Var of variable
  | BinOp of bin_float_expr
  | UnaryOp of unary_float_expr
and expr =
  | FloatExpr of float_expr
  | BinOp of bin_expr
  | UnaryOp of unary_expr
  | V2 of vector2
  | V3 of vector3
  | V4 of vector4
and unary_float_expr =
{
  op: string;
  evals: float_expr;
}
and bin_float_expr =
{
  op: string;
  lhs: float_expr;
  rhs: float_expr;
}
and unary_expr =
{
  op: string;
  evals: expr;
}
and bin_expr =
{
  op: string;
  lhs: expr;
  rhs: expr;
}
and vector2 = float_expr * float_expr
and vector3 = 
  | V2F of vector2 * float_expr
  | FV2 of float_expr * vector2
  | FFF of float_expr * float_expr * float_expr
and vector4 =
  | FFFF of float_expr * float_expr * float_expr * float_expr
  | V2FF of vector2 * float_expr * float_expr
  | FV2F of float_expr * vector2 * float_expr
  | FFV2 of float_expr * float_expr * vector2
  | V2V2 of vector2 * vector2
  | V3F of vector3 * float_expr
  | FV3 of float_expr * vector3

type input =
{
  name: string;
  typ: string; (* The type of the input *)
}

type vert_prog =
{
  version: int;
  inputs: input list;
  pos: float_expr;
}

type frag_prog =
{
  version: int;
  inputs: input list;
  color: float_expr;
}

type program = Vertex of vert_prog | Frag of frag_prog

let rec compile_float_expr (fe: float_expr) =
  let cfe = compile_float_expr in
  match fe with
  | Var v -> v.name
  | Const c -> Printf.sprintf "%f" c
  | BinOp b -> cfe b.lhs ^ b.op ^ cfe b.rhs
  | UnaryOp u -> u.op ^ cfe u.evals
and compile_vector2 (vec: vector2) =
  let (x, y) = vec in
  let cfe = compile_float_expr in
  "vec2(" ^ cfe x ^ ", " ^ cfe y ^ ")"
and compile_vector3 (vec: vector3) =
  let cfe = compile_float_expr in
  match vec with
  | FFF (x, y, z) -> "vec3(" ^ cfe x ^ ", " ^ cfe y ^ ", " ^ cfe z ^ ")"
  | V2F ((x, y), z) -> "vec3(" ^ cfe x ^ ", " ^ cfe y ^ ", " ^ cfe z ^ ")"
  | FV2 (x, (y, z)) -> "vec3(" ^ cfe x ^ ", " ^ cfe y ^ ", " ^ cfe z ^ ")"
and compile_vector4 (vec: vector4) =
  let cfe = compile_float_expr in
  let cv2 = compile_vector2 in
  let cv3 = compile_vector3 in
  match vec with
  | FFFF (x, y, z, w) -> "vec4(" ^ cfe x ^ ", " ^ cfe y ^ ", " ^ cfe z ^ ", " ^ cfe w ^ ")"
  | V2FF (v, z, w) -> "vec4(" ^ cv2 v ^ ", " ^ cfe z ^ ", " ^ cfe w ^ ")"
  | FV2F (x, v, w) -> "vec4(" ^ cfe x ^ ", " ^ cv2 v ^ ", " ^ cfe w ^ ")"
  | FFV2 (x, y, v) -> "vec4(" ^ cfe x ^ ", " ^ cfe y ^ ", " ^ cv2 v ^ ")"
  | V2V2 (v1, v2) -> "vec4(" ^ cv2 v1 ^ ", " ^ cv2 v2 ^ ")"
  | V3F (v, w) -> "vec4(" ^ cv3 v ^ ", " ^ cfe w ^ ")"
  | FV3 (x, v) -> "vec4(" ^ cfe x ^ ", " ^ cv3 v ^ ")"
and compile_unary_expr (ue: unary_expr) = ue.op ^ "(" ^ compile_expr ue.evals ^ ")"
and compile_bin_expr (be: bin_expr) = compile_expr be.lhs ^ be.op ^ compile_expr be.rhs
and compile_expr (e: expr) =
  match e with
  | FloatExpr fe -> compile_float_expr fe
  | BinOp be -> compile_bin_expr be
  | UnaryOp ue -> compile_unary_expr ue
  | V2 v -> compile_vector2 v
  | V3 v -> compile_vector3 v
  | V4 v -> compile_vector4 v

let compile_inputs (inputs: input list) = "TODO"

let compile_version (n : int) = "#version "
let preamble = "int main() {\n"
let epilogue = "}"

let compile (p: program): string = 
  match p with
  | Vertex vp -> compile_version vp.version ^
                 compile_inputs vp.inputs ^
                 preamble ^
                 epilogue
  | Frag fp -> compile_version fp.version ^
               compile_inputs fp.inputs ^
               preamble ^
               epilogue
