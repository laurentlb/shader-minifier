module internal Typer

// Best-effort typing of expressions, computed on demand.
// The typer never fails: when it can't tell, it returns Unknown (e.g. macros, unresolved
// names, unsupported constructs). Callers must treat Unknown conservatively.
//
// Variables are typed through Ident.Declaration, which is set by Analyzer.resolve.
// Idents created during a rewrite pass are not resolved yet, so they are Unknown until the next pass.

open Ast

[<RequireQualifiedAccess>]
type Prim = Bool | Int | UInt | Float | Double

[<RequireQualifiedAccess>]
type Ty =
    | Unknown
    | Scalar of Prim
    | Vector of Prim * size: int
    | Sampler of Prim // the type of the texels, e.g. Int for isampler2D. Not shadow samplers.
    // TODO: Matrix, Array, Struct, and other opaque types.

    member this.isScalar =
        match this with
        | Scalar _ -> true
        | _ -> false
    member this.isScalarOrVector =
        match this with
        | Scalar _ | Vector _ -> true
        | _ -> false

// Parse a builtin type name, e.g. "float" or "ivec3".
// TODO: matrix types, HLSL type names (float3, half...).
let private ofTypeName = function
    | "bool" -> Ty.Scalar Prim.Bool
    | "int" -> Ty.Scalar Prim.Int
    | "uint" -> Ty.Scalar Prim.UInt
    | "float" -> Ty.Scalar Prim.Float
    | "double" -> Ty.Scalar Prim.Double
    | name when Builtin.builtinVectorTypes.Contains name ->
        // e.g. "ivec3" is "i" + "vec" + "3"
        let size = int name[name.Length - 1] - int '0'
        match name.Substring(0, name.Length - 4) with
        | "" -> Ty.Vector (Prim.Float, size)
        | "b" -> Ty.Vector (Prim.Bool, size)
        | "i" -> Ty.Vector (Prim.Int, size)
        | "u" -> Ty.Vector (Prim.UInt, size)
        | "d" -> Ty.Vector (Prim.Double, size)
        | _ -> Ty.Unknown
    | name when name.StartsWith "sampler" && not (name.Contains "Shadow") -> Ty.Sampler Prim.Float
    | name when name.StartsWith "isampler" -> Ty.Sampler Prim.Int
    | name when name.StartsWith "usampler" -> Ty.Sampler Prim.UInt
    | _ -> Ty.Unknown

let private ofType (ty: Type) =
    match ty.name with
    | TypeName name when ty.arraySizes.IsEmpty -> ofTypeName name.Name
    | _ -> Ty.Unknown

let private ofVarDecl (vd: VarDecl) =
    if vd.decl.sizes.IsEmpty then ofType vd.ty else Ty.Unknown

// The type that both operands are converted to, e.g. float for an int and a float.
let private commonPrim p1 p2 =
    let rank = function
        | Prim.Int -> Some 0
        | Prim.UInt -> Some 1
        | Prim.Float -> Some 2
        | Prim.Double -> Some 3
        | Prim.Bool -> None
    match rank p1, rank p2 with
    | Some r1, Some r2 -> Some (if r1 >= r2 then p1 else p2)
    | _ -> None

// Matches a float or double type, scalar or vector.
// Builtin function calls are typed only when their arguments match this pattern:
// with an int argument, the result can be a float, e.g. `sin(1)`.
let private (|FloatingPoint|_|) = function
    | Ty.Scalar (Prim.Float | Prim.Double) | Ty.Vector ((Prim.Float | Prim.Double), _) as ty -> Some ty
    | _ -> None

// Type of a call to a builtin function or constructor, given the types of its arguments.
// TODO: matrix functions, functions returning bool vectors.
let private ofBuiltinCall name (argTypes: Ty list) =
    match argTypes with
    | _ when Builtin.castFunctions.Contains name -> ofTypeName name // constructor, e.g. vec3(...)
    | Ty.Sampler prim :: _ when Builtin.textureFunctions.Contains name -> Ty.Vector (prim, 4)
    // Functions with int overloads, e.g. max(int, int) is an int, max(int, float) a float.
    | (Ty.Scalar prim | Ty.Vector (prim, _)) as first :: rest when Builtin.intOverloadFunctions.Contains name ->
        let common = rest |> List.fold (fun acc ty ->
            match acc, ty with
            | Some p1, (Ty.Scalar p2 | Ty.Vector (p2, _)) -> commonPrim p1 p2
            | _ -> None) (Some prim)
        match common, first with
        | Some p, Ty.Scalar _ -> Ty.Scalar p
        | Some p, Ty.Vector (_, size) -> Ty.Vector (p, size)
        | _ -> Ty.Unknown
    | FloatingPoint ty :: _ when Builtin.sameTypeAsFirstArgFunctions.Contains name -> ty
    | _ when Builtin.sameTypeAsLastArgFunctions.Contains name ->
        match List.tryLast argTypes with
        | Some (FloatingPoint ty) -> ty
        | _ -> Ty.Unknown
    | FloatingPoint (Ty.Scalar prim | Ty.Vector (prim, _)) :: _ when Builtin.scalarResultFunctions.Contains name -> Ty.Scalar prim
    | _ -> Ty.Unknown

let private ofSwizzle (ty: Ty) (field: string) =
    match ty with
    | Ty.Vector (prim, size) when Builtin.isFieldSwizzle field && field.Length <= 4
                                  && Seq.forall (fun c -> Builtin.swizzleIndex c < size) field ->
        if field.Length = 1 then Ty.Scalar prim else Ty.Vector (prim, field.Length)
    | _ -> Ty.Unknown // TODO: struct fields, swizzles on scalars

// Type of `e1 op e2`, for an arithmetic operator, e.g. vec3 for `2 * v` with a vec3 `v`.
let private ofArithmetic t1 t2 =
    match t1, t2 with
    | Ty.Scalar p1, Ty.Scalar p2 -> commonPrim p1 p2 |> Option.map Ty.Scalar
    | Ty.Scalar p1, Ty.Vector (p2, size)
    | Ty.Vector (p1, size), Ty.Scalar p2 -> commonPrim p1 p2 |> Option.map (fun p -> Ty.Vector (p, size))
    | Ty.Vector (p1, size1), Ty.Vector (p2, size2) when size1 = size2 ->
        commonPrim p1 p2 |> Option.map (fun p -> Ty.Vector (p, size1))
    | _ -> None // TODO: matrices
    |> Option.defaultValue Ty.Unknown

let rec typeOf = function
    | Int (_, "") -> Ty.Scalar Prim.Int
    | Int (_, ("u" | "U")) -> Ty.Scalar Prim.UInt
    | Float (_, ("" | "f" | "F")) -> Ty.Scalar Prim.Float
    | Float (_, ("lf" | "LF")) -> Ty.Scalar Prim.Double
    | ResolvedVariableUse (_, vd) -> ofVarDecl vd
    | Dot (e, field) -> ofSwizzle (typeOf e) field.Name
    | FunCall (Op ("-" | "+"), [e]) -> typeOf e
    | FunCall (Op ",", [_; e]) -> typeOf e
    | FunCall (Op "?:", [_; e1; e2]) ->
        let ty = typeOf e1
        if ty = typeOf e2 then ty else Ty.Unknown
    | FunCall (Op ("+" | "-" | "*" | "/"), [e1; e2]) -> ofArithmetic (typeOf e1) (typeOf e2)
    | FunCall (Var f, args) ->
        let argTypes = List.map typeOf args
        match f.Declaration with
        // A builtin overload may be called instead, unless the parameter types match exactly.
        | Declaration.UserFunction fd when not (Builtin.builtinFunctions.Contains f.Name) -> ofType fd.funcType.retType
        | Declaration.UserFunction fd when not (List.contains Ty.Unknown argTypes)
                && argTypes = [for ty, _ in fd.funcType.args -> ofType ty] -> ofType fd.funcType.retType
        | Declaration.BuiltinFunction -> ofBuiltinCall f.Name argTypes
        | _ -> Ty.Unknown // e.g. overloaded functions
    // TODO: other operators, struct constructors, subscripts, bool literals, half and long suffixes.
    | _ -> Ty.Unknown

// Whether `t1 * t2` is equal to `t2 * t1`.
// The multiplication is not commutative with matrices, unless the other operand is a scalar.
let isCommutativeMul (t1: Ty) (t2: Ty) =
    t1.isScalar || t2.isScalar || (t1.isScalarOrVector && t2.isScalarOrVector)
