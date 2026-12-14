namespace FShade.WGSL

open System
open System.Collections.Generic
open System.Globalization
open System.Text
open System.Text.RegularExpressions

open FShade
open FShade.Imperative
open Aardvark.Base

/// Configuration of the WGSL backend.
type Config =
    {
        /// Bind group receiving every binding of the generated module. WGSL
        /// requires an explicit group for each binding; using a single group
        /// keeps the host code (and the `GPUBindGroupLayout`) simple.
        group : int
    }

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Config =
    let defaultConfig = { group = 0 }

// ---------------------------------------------------------------------------
// Analysis helpers
// ---------------------------------------------------------------------------

module internal Analysis =

    let children (e : CExpr) : list<CExpr> =
        match e with
        | CVar _ | CValue _ -> []
        | CCall(_, args) | CCallIntrinsic(_, _, args) -> Array.toList args
        | CConditional(_, c, i, e) -> [c; i; e]
        | CReadInput(_, _, _, index) -> Option.toList index
        | CNeg(_, v) | CNot(_, v) | CTranspose(_, v) | CBitNot(_, v) | CConvert(_, v)
        | CConvertMatrix(_, v) | CVecLength(_, v) | CVecSwizzle(_, v, _)
        | CAddressOf(_, v) | CField(_, v, _) -> [v]
        | CAdd(_, l, r) | CSub(_, l, r) | CMul(_, l, r) | CDiv(_, l, r) | CMod(_, l, r)
        | CMulMatMat(_, l, r) | CMulMatVec(_, l, r) | CMulVecMat(_, l, r)
        | CDot(_, l, r) | CCross(_, l, r) | CVecItem(_, l, r)
        | CBitAnd(_, l, r) | CBitOr(_, l, r) | CBitXor(_, l, r)
        | CLeftShift(_, l, r) | CRightShift(_, l, r)
        | CMatrixRow(_, l, r) | CMatrixCol(_, l, r) | CItem(_, l, r)
        | CAnd(l, r) | COr(l, r)
        | CVecAnyEqual(l, r) | CVecAllNotEqual(l, r) | CVecAnyLess(l, r) | CVecAllLess(l, r)
        | CVecAnyLequal(l, r) | CVecAllLequal(l, r) | CVecAnyGreater(l, r) | CVecAllGreater(l, r)
        | CVecAnyGequal(l, r) | CVecAllGequal(l, r)
        | CLess(l, r) | CLequal(l, r) | CGreater(l, r) | CGequal(l, r) | CEqual(l, r) | CNotEqual(l, r) -> [l; r]
        | CMatrixElement(_, m, r, c) -> [m; r; c]
        | CNewVector(_, es) | CNewMatrix(_, es) | CMatrixFromRows(_, es) | CMatrixFromCols(_, es) | CNewStruct(_, es) -> es
        | CDebugPrintf(f, vs) -> f :: Array.toList vs

    let rec exists (f : CExpr -> bool) (e : CExpr) =
        f e || (children e |> List.exists (exists f))

    /// True when evaluating the expression may have side effects (it calls a
    /// function of the module).
    let hasCall (e : CExpr) =
        e |> exists (function CCall _ -> true | _ -> false)

    let rec private lexprs (e : CLExpr) : list<CExpr> =
        match e with
        | CLVar _ -> []
        | CLField(_, t, _) | CLVecSwizzle(_, t, _) -> lexprs t
        | CLItem(_, t, i) -> [t; i]
        | CLPtr(_, e) -> [e]
        | CLMatrixElement(_, m, r, c) -> r :: c :: lexprs m
        | CLInput(_, _, _, i) -> Option.toList i

    let private rexprs (e : CRExpr) =
        match e with
        | CRExpr e -> [e]
        | CRArray(_, es) -> es

    /// All expressions that occur directly in the statement (not recursive
    /// into the expressions themselves).
    let rec statementExprs (s : CStatement) : list<CExpr> =
        match s with
        | CNop | CReturn | CBreak | CContinue -> []
        | CDo e | CReturnValue e -> [e]
        | CDeclare(_, r) -> r |> Option.map rexprs |> Option.defaultValue []
        | CWrite(l, v) -> v :: lexprs l
        | CIncrement(_, l) | CDecrement(_, l) -> lexprs l
        | CSequential ss | CIsolated ss -> ss |> List.collect statementExprs
        | CWriteOutput(_, i, v) -> Option.toList i @ rexprs v
        | CFor(i, c, s, b) -> c :: (statementExprs i @ statementExprs s @ statementExprs b)
        | CWhile(g, b) | CDoWhile(g, b) -> g :: statementExprs b
        | CIfThenElse(c, i, e) -> c :: (statementExprs i @ statementExprs e)
        | CSwitch(v, cases) -> v :: (cases |> Array.toList |> List.collect (snd >> statementExprs))

    /// Names of the module functions called by the statement.
    let calledFunctions (s : CStatement) : Set<string> =
        let result = HashSet<string>()
        let rec visit (e : CExpr) =
            match e with
            | CCall(f, _) -> result.Add f.name |> ignore
            | _ -> ()
            children e |> List.iter visit
        statementExprs s |> List.iter visit
        Set.ofSeq result

    let rec private iterStatements (f : CStatement -> unit) (s : CStatement) =
        f s
        match s with
        | CSequential ss | CIsolated ss -> ss |> List.iter (iterStatements f)
        | CFor(i, _, st, b) -> iterStatements f i; iterStatements f st; iterStatements f b
        | CWhile(_, b) | CDoWhile(_, b) -> iterStatements f b
        | CIfThenElse(_, i, e) -> iterStatements f i; iterStatements f e
        | CSwitch(_, cases) -> cases |> Array.iter (snd >> iterStatements f)
        | _ -> ()

    let rec private exprRoot (e : CExpr) =
        match e with
        | CVar v -> Some v.name
        | CField(_, t, _) | CItem(_, t, _) | CVecSwizzle(_, t, _) | CVecItem(_, t, _)
        | CMatrixElement(_, t, _, _) | CAddressOf(_, t) -> exprRoot t
        | _ -> None

    let rec private lexprRoot (e : CLExpr) =
        match e with
        | CLVar v -> Some v.name
        | CLField(_, t, _) | CLVecSwizzle(_, t, _) | CLMatrixElement(_, t, _, _) -> lexprRoot t
        | CLItem(_, t, _) | CLPtr(_, t) -> exprRoot t
        | CLInput _ -> None

    /// Names of the variables that are modified by the statement: assigned,
    /// or passed to a by-reference parameter.
    let mutatedVariables (s : CStatement) : Set<string> =
        let result = HashSet<string>()
        let add (o : option<string>) = o |> Option.iter (result.Add >> ignore)

        let rec visit (e : CExpr) =
            match e with
            | CCall(f, args) when f.parameters.Length = args.Length ->
                (f.parameters, args) ||> Array.iter2 (fun p a ->
                    if p.modifier <> CParameterModifier.In then add (exprRoot a))
            | CAddressOf(_, t) -> add (exprRoot t)
            | _ -> ()
            children e |> List.iter visit

        s |> iterStatements (fun st ->
            match st with
            | CWrite(l, _) | CIncrement(_, l) | CDecrement(_, l) -> add (lexprRoot l)
            | _ -> ())
        statementExprs s |> List.iter visit
        Set.ofSeq result

    /// Names of the uniforms (including storage buffers) the statement uses.
    let usedUniforms (s : CStatement) : Set<string> =
        let result = HashSet<string>()
        let rec visit (e : CExpr) =
            match e with
            | CReadInput(ParameterKind.Uniform, _, name, _) -> result.Add name |> ignore
            | _ -> ()
            children e |> List.iter visit
        let rec visitL (l : CLExpr) =
            match l with
            | CLInput(ParameterKind.Uniform, _, name, _) -> result.Add name |> ignore
            | CLField(_, t, _) | CLVecSwizzle(_, t, _) | CLMatrixElement(_, t, _, _) -> visitL t
            | _ -> ()
        s |> iterStatements (fun st ->
            match st with
            | CWrite(l, _) | CIncrement(_, l) | CDecrement(_, l) -> visitL l
            | _ -> ())
        statementExprs s |> List.iter visit
        Set.ofSeq result

// ---------------------------------------------------------------------------
// Binding layout
// ---------------------------------------------------------------------------

/// A `var<workgroup>` declaration backing an `allocateShared` buffer.
type internal WGSLWorkgroupVar =
    {
        name     : string
        typeName : string
    }

type internal Layout =
    {
        uniformBuffers : WGSLUniformBuffer list
        /// uniform field name -> WGSL expression reading it (e.g. "globals.view")
        uniformExpr    : Map<string, string>
        storageBuffers : WGSLStorageBuffer list
        storageExpr    : Map<string, string>
        textures       : WGSLTextureBinding list
        samplers       : WGSLSamplerBinding list
        /// FShade sampler name -> (texture variable, sampler variable)
        samplerExpr    : Map<string, string * string>
        /// workgroup-address-space declarations (`allocateShared`)
        workgroupVars  : WGSLWorkgroupVar list
    }

module internal Layout =

    let private lowerFirst (s : string) =
        if s.Length = 0 then "u"
        else string (Char.ToLowerInvariant s.[0]) + s.Substring 1

    let textureVar (sampler : string) = Keywords.sanitize sampler + "Texture"
    let samplerVar (sampler : string) = Keywords.sanitize sampler + "Sampler"

    let private (|SamplerUniform|_|) (t : CType) =
        match t with
        | CType.CIntrinsic { tag = (:? WGSLSamplerType as s) } -> Some s.texture
        | _ -> None

    let build (config : Config) (compute : bool) (textureInfos : Map<string, list<string * SamplerState>>) (uniforms : CUniform list) : Layout =
        let mutable binding = 0
        let nextBinding () =
            let b = binding
            binding <- binding + 1
            b

        let isSampler (u : CUniform) =
            match u.cUniformType with
            | SamplerUniform _ -> true
            | CType.CArray(SamplerUniform _, _) ->
                unsupported "'%s' is an array of samplers: WebGPU has no arrays of bindings" u.cUniformName
            | _ -> false

        let samplerUniforms, uniforms = uniforms |> List.partition isSampler
        let samplerUniforms = samplerUniforms |> List.sortBy (fun u -> u.cUniformName)

        let storage =
            uniforms
            |> List.filter (fun u -> u.cUniformBuffer = Some "StorageBuffer")
            |> List.sortBy (fun u -> u.cUniformName)

        let bufferFields =
            uniforms
            |> List.filter (fun u -> u.cUniformBuffer <> Some "StorageBuffer" && u.cUniformBuffer <> Some "SharedMemory")
            |> List.groupBy (fun u -> Option.defaultValue "Uniforms" u.cUniformBuffer)
            |> List.sortBy fst

        let shared =
            uniforms
            |> List.filter (fun u -> u.cUniformBuffer = Some "SharedMemory")
            |> List.sortBy (fun u -> u.cUniformName)

        let mutable uniformExpr = Map.empty

        let workgroupVars =
            shared |> List.map (fun u ->
                if not compute then
                    unsupported "'%s' uses workgroup memory, which is only available in compute shaders" u.cUniformName

                let ty = WGSLType.ofCType u.cUniformType
                let name = Keywords.sanitize u.cUniformName
                uniformExpr <- Map.add u.cUniformName name uniformExpr
                { name = name; typeName = WGSLType.name ty })

        let uniformBuffers =
            bufferFields |> List.map (fun (scope, fields) ->
                let sanitizedScope = Keywords.sanitize scope
                let structName = sanitizedScope + "Data"
                let varName =
                    let v = lowerFirst sanitizedScope
                    if v = sanitizedScope || Keywords.isReserved v then v + "Buf" else v

                // `bool` is not host-shareable: store it as `u32`.
                let typed =
                    fields |> List.map (fun u ->
                        match WGSLType.ofCType u.cUniformType with
                        | Scalar WGSLScalar.Bool -> u, Scalar WGSLScalar.U32, true
                        | t -> u, t, false)

                for (u, t, _) in typed do WGSLType.validateUniform u.cUniformName t

                let wfields = typed |> List.map (fun (u, t, _) -> Keywords.sanitize u.cUniformName, t)
                let laidOut = WGSLType.structFields wfields

                let fields' =
                    (typed, laidOut) ||> List.map2 (fun (u, t, isBool) (n, _, offset, size) ->
                        let read = varName + "." + n
                        uniformExpr <- Map.add u.cUniformName (if isBool then sprintf "(%s != 0u)" read else read) uniformExpr
                        { name = n; ctype = u.cUniformType; typeName = WGSLType.memberAttributes t + WGSLType.name t; offset = offset; size = size })

                {
                    group   = config.group
                    binding = nextBinding ()
                    name    = structName
                    varName = varName
                    scope   = Some scope
                    fields  = fields'
                    size    = WGSLType.size (WGSLType.Struct(structName, wfields))
                })

        let mutable storageExpr = Map.empty

        let storageBuffers =
            storage |> List.map (fun u ->
                let binding = nextBinding ()
                let ty =
                    match u.cUniformType with
                    | CType.CPointer _ | CType.CArray _ -> WGSLType.ofCType u.cUniformType
                    | t -> failwithf "[WGSL] '%s' is not a valid storage buffer type (%A)" u.cUniformName t

                let access =
                    match u.cUniformDecorations |> List.tryPick (function UniformDecoration.BufferAccess a -> Some a | _ -> None) with
                    | Some StorageAccess.Read -> "read"
                    | _ -> "read_write"

                let name = Keywords.sanitize u.cUniformName
                storageExpr <- Map.add u.cUniformName name storageExpr

                {
                    group    = config.group
                    binding  = binding
                    name     = name
                    typeName = WGSLType.name ty
                    access   = access
                })

        let samplerInfos =
            samplerUniforms |> List.map (fun u ->
                let texture =
                    match u.cUniformType with
                    | SamplerUniform t -> t
                    | _ -> failwith "[WGSL] internal error: not a sampler"
                let info = Map.tryFind u.cUniformName textureInfos |> Option.bind List.tryHead
                u.cUniformName, texture, info)

        let textures : WGSLTextureBinding list =
            samplerInfos |> List.map (fun (name, texture, info) ->
                {
                    group    = config.group
                    binding  = nextBinding ()
                    name     = textureVar name
                    typeName = WGSLType.name (WGSLType.Texture texture)
                    sampler  = name
                    texture  = info |> Option.map fst
                })

        let samplers : WGSLSamplerBinding list =
            samplerInfos |> List.map (fun (name, texture, info) ->
                {
                    group    = config.group
                    binding  = nextBinding ()
                    name     = samplerVar name
                    typeName = WGSLType.name (WGSLType.Sampler texture.isShadow)
                    sampler  = name
                    state    = info |> Option.map snd
                })

        {
            uniformBuffers = uniformBuffers
            uniformExpr    = uniformExpr
            storageBuffers = storageBuffers
            storageExpr    = storageExpr
            textures       = textures
            samplers       = samplers
            samplerExpr    = samplerInfos |> List.map (fun (name, _, _) -> name, (textureVar name, samplerVar name)) |> Map.ofList
            workgroupVars  = workgroupVars
        }

// ---------------------------------------------------------------------------
// Expression / statement emission
// ---------------------------------------------------------------------------

/// Mutable state shared by everything that is emitted for one module.
type internal Context(layout : Layout, compute : bool) =
    let helperNames = HashSet<string>()
    let helpers = List<string>()
    let mutable pre = List<string>()
    let mutable temp = 0

    member x.Layout = layout
    member x.Compute = compute

    /// Module-level helper functions (emitted once, at the end of the module).
    member x.Helpers = helpers

    member x.Helper(name : string, code : unit -> string) =
        if helperNames.Add name then helpers.Add(code ())
        name

    member x.Fresh() =
        let n = temp
        temp <- temp + 1
        sprintf "wgsl_t%d" n

    /// Adds a statement that has to run before the statement that contains
    /// the expression which is currently emitted.
    member x.Hoist(statement : string) =
        pre.Add statement

    /// Runs the action and returns the statements it hoisted.
    member x.Capture(action : unit -> 'a) : 'a * list<string> =
        let old = pre
        pre <- List<string>()
        try
            let res = action ()
            res, Seq.toList pre
        finally
            pre <- old

type internal Scope =
    {
        ctx         : Context
        /// Some true: implicit derivatives are available (fragment stage only)
        /// Some false: never reached from a fragment stage
        /// None: reached from fragment and other stages
        implicitLod : option<bool>
        /// semantic -> expression reading the entry point input
        inputExpr   : Map<string, string>
        /// semantic -> (lvalue, WGSL type) for the entry point output; None
        /// for outputs WebGPU does not have (their value is discarded)
        outputExpr  : Map<string, option<string * WGSLType>>
        outputVar   : string option
        /// parameters declared as `ptr<function, T>` (FShade by-ref parameters)
        pointers    : Set<string>
        /// parameters passed by value: they are immutable in WGSL, so their
        /// address cannot be taken
        valueParams : Set<string>
    }

module internal Emit =

    let indent (s : string) =
        if s = "" then ""
        else
            s.Split('\n')
            |> Array.map (fun l -> if l.Length > 0 then "    " + l else l)
            |> String.concat "\n"

    let private swizzle (c : list<CVecComponent>) =
        c |> List.map (fun c ->
            match c with
            | CVecComponent.X -> "x"
            | CVecComponent.Y -> "y"
            | CVecComponent.Z -> "z"
            | _ -> "w") |> String.concat ""

    let wty (t : CType) = WGSLType.ofCType t
    let private tname (t : CType) = WGSLType.name (WGSLType.ofCType t)

    let private isSamplerType (t : CType) =
        match t with
        | CType.CIntrinsic { tag = (:? WGSLSamplerType) } -> true
        | _ -> false

    let private simple = Regex(@"^[A-Za-z_][A-Za-z0-9_.]*$|^-?[0-9][0-9A-Za-z.+-]*$", RegexOptions.Compiled)

    /// Makes sure the expression can be used several times without being
    /// evaluated several times.
    let private once (s : Scope) (text : string) =
        if simple.IsMatch text then text
        else
            let t = s.ctx.Fresh()
            s.ctx.Hoist(sprintf "let %s = %s;" t text)
            t

    // -- type helpers ---------------------------------------------------------

    let private withScalar (scalar : WGSLScalar) (t : WGSLType) =
        match t with
        | Scalar _ -> Scalar scalar
        | Vector(d, _) -> Vector(d, scalar)
        | t -> t

    let private scalarOf (t : WGSLType) =
        match t with
        | Scalar s | Vector(_, s) -> Some s
        | _ -> None

    let private isNumeric (t : WGSLType) =
        match t with
        | Scalar s | Vector(_, s) -> s <> WGSLScalar.Bool
        | _ -> false

    let private isFloat (t : WGSLType) = scalarOf t = Some WGSLScalar.F32
    let private isInt (t : WGSLType) = (match scalarOf t with Some (WGSLScalar.I32 | WGSLScalar.U32) -> true | _ -> false)

    /// Converts a value of type `from` to `target` (WGSL has no implicit
    /// conversions). Scalars are splatted to vectors.
    let private conv (target : WGSLType) (from : WGSLType) (text : string) =
        if target = from then text
        else
            match target, from with
            | Vector(_, ts), Scalar fs when ts <> fs ->
                sprintf "%s(%s(%s))" (WGSLType.name target) (WGSLType.scalarName ts) text
            | (Scalar _ | Vector _), (Scalar _ | Vector _) ->
                sprintf "%s(%s)" (WGSLType.name target) text
            | _ ->
                failwithf "[WGSL] cannot convert %A to %A" from target

    /// The widest shape among the given types (a vector if there is one).
    let private widest (types : seq<WGSLType>) =
        types
        |> Seq.tryFind (function Vector _ -> true | _ -> false)
        |> Option.defaultWith (fun () -> Seq.head types)

    // -- literals -------------------------------------------------------------

    let private formatFloat (s : Scope) (v : float) =
        // WGSL rejects constant expressions that evaluate to NaN or infinity,
        // so these values are produced at runtime.
        let bits (name : string) (pattern : string) =
            let fn =
                s.ctx.Helper(name, fun () ->
                    sprintf "fn %s() -> f32 {\n    var bits = %s;\n    return bitcast<f32>(bits);\n}" name pattern)
            fn + "()"

        if Double.IsNaN v then bits "wgsl_nan" "0x7fc00000u"
        elif Double.IsPositiveInfinity v then bits "wgsl_inf" "0x7f800000u"
        elif Double.IsNegativeInfinity v then bits "wgsl_neg_inf" "0xff800000u"
        else
            let str = v.ToString("R", CultureInfo.InvariantCulture)
            if str.Contains "." || str.Contains "e" || str.Contains "E" then str
            else str + ".0"

    let private emitLiteral (s : Scope) (t : CType) (l : CLiteral) =
        match l with
        | CLiteral.CBool v -> if v then "true" else "false"
        | CLiteral.Null -> "0"
        | CLiteral.CIntegral v ->
            match t with
            | CType.CInt(false, _) -> sprintf "%du" v
            | CType.CFloat _ -> formatFloat s (float v)
            | _ -> string v
        | CLiteral.CFractional v -> formatFloat s v
        | CLiteral.CString _ -> unsupported "strings are not available in WGSL"

    // -- helper functions -----------------------------------------------------

    let private inverseHelper (s : Scope) (dim : int) =
        let name = sprintf "wgsl_inverse%d" dim
        s.ctx.Helper(name, fun () ->
            match dim with
            | 2 ->
                "fn wgsl_inverse2(m: mat2x2<f32>) -> mat2x2<f32> {\n" +
                "    let d = 1.0 / determinant(m);\n" +
                "    return mat2x2<f32>(m[1][1] * d, -m[0][1] * d, -m[1][0] * d, m[0][0] * d);\n" +
                "}"
            | 3 ->
                "fn wgsl_inverse3(m: mat3x3<f32>) -> mat3x3<f32> {\n" +
                "    let a = cross(m[1], m[2]);\n" +
                "    let b = cross(m[2], m[0]);\n" +
                "    let c = cross(m[0], m[1]);\n" +
                "    let d = 1.0 / dot(m[0], a);\n" +
                "    return transpose(mat3x3<f32>(a * d, b * d, c * d));\n" +
                "}"
            | 4 ->
                "fn wgsl_inverse4(m: mat4x4<f32>) -> mat4x4<f32> {\n" +
                "    let a = m[0].xyz;\n" +
                "    let b = m[1].xyz;\n" +
                "    let c = m[2].xyz;\n" +
                "    let d = m[3].xyz;\n" +
                "    let x = m[0].w;\n" +
                "    let y = m[1].w;\n" +
                "    let z = m[2].w;\n" +
                "    let w = m[3].w;\n" +
                "    var s = cross(a, b);\n" +
                "    var t = cross(c, d);\n" +
                "    var u = a * y - b * x;\n" +
                "    var v = c * w - d * z;\n" +
                "    let invDet = 1.0 / (dot(s, v) + dot(t, u));\n" +
                "    s *= invDet;\n" +
                "    t *= invDet;\n" +
                "    u *= invDet;\n" +
                "    v *= invDet;\n" +
                "    let r0 = cross(b, v) + t * y;\n" +
                "    let r1 = cross(v, a) - t * x;\n" +
                "    let r2 = cross(d, u) + s * w;\n" +
                "    let r3 = cross(u, c) - s * z;\n" +
                "    return transpose(mat4x4<f32>(\n" +
                "        vec4<f32>(r0, -dot(b, t)),\n" +
                "        vec4<f32>(r1, dot(a, t)),\n" +
                "        vec4<f32>(r2, -dot(d, s)),\n" +
                "        vec4<f32>(r3, dot(c, s))));\n" +
                "}"
            | d -> failwithf "[WGSL] invalid matrix dimension %d" d)

    /// WGSL has no matrix-to-matrix constructors. Missing elements are taken
    /// from the identity matrix (like the GLSL constructors do).
    let private matrixConvertHelper (s : Scope) (fromCols : int, fromRows : int) (toCols : int, toRows : int) =
        let name = sprintf "wgsl_mat%dx%d_from_mat%dx%d" toCols toRows fromCols fromRows
        s.ctx.Helper(name, fun () ->
            let columns =
                List.init toCols (fun c ->
                    let comps =
                        List.init toRows (fun r ->
                            if c < fromCols && r < fromRows then sprintf "m[%d][%d]" c r
                            elif c = r then "1.0"
                            else "0.0")
                    sprintf "vec%d<f32>(%s)" toRows (String.concat ", " comps))
            sprintf "fn %s(m: mat%dx%d<f32>) -> mat%dx%d<f32> {\n    return mat%dx%d<f32>(%s);\n}"
                name fromCols fromRows toCols toRows toCols toRows (String.concat ", " columns))

    let private matrixEqualHelper (s : Scope) (cols : int, rows : int) =
        let name = sprintf "wgsl_mat%dx%d_equal" cols rows
        s.ctx.Helper(name, fun () ->
            let checks = List.init cols (fun c -> sprintf "all(a[%d] == b[%d])" c c) |> String.concat " && "
            sprintf "fn %s(a: mat%dx%d<f32>, b: mat%dx%d<f32>) -> bool {\n    return %s;\n}" name cols rows cols rows checks)

    // -- expressions ----------------------------------------------------------

    let rec emitExpr (s : Scope) (e : CExpr) : string =
        match e with
        | CVar v ->
            let name = Keywords.sanitize v.name
            if Set.contains v.name s.pointers then sprintf "(*%s)" name else name

        | CValue(t, lit) -> emitLiteral s t lit

        | CCall(f, args) ->
            let args = Array.toList args
            let byRef =
                if f.parameters.Length = args.Length then
                    f.parameters |> Array.toList |> List.map (fun p -> p.modifier <> CParameterModifier.In)
                else
                    args |> List.map (fun _ -> false)

            // the value (or, for by-reference parameters, the target) of each argument
            let values =
                (args, byRef) ||> List.map2 (fun a byRef ->
                    if isSamplerType a.ctype then None
                    elif byRef then (match a with CAddressOf(_, t) -> Some t | a -> Some a)
                    else Some a)

            let texts = emitArgs s (List.choose id values)

            let mutable remaining = texts
            let mutable writeBack = []

            let argTexts =
                (args, values, byRef) |||> List.map3 (fun arg value byRef ->
                    match value with
                    | None ->
                        // samplers are passed as a texture and a sampler
                        let tex, sam = samplerPair s arg
                        [tex; sam]
                    | Some value ->
                        let text = List.head remaining
                        remaining <- List.tail remaining
                        if not byRef then
                            [text]
                        else
                            match value with
                            | CVar v when Set.contains v.name s.pointers ->
                                // already a pointer: pass it on
                                [Keywords.sanitize v.name]
                            | CVar v when not (Set.contains v.name s.valueParams) ->
                                ["&" + text]
                            | _ ->
                                // WGSL only accepts pointers to whole local
                                // variables. Everything else is copied in and
                                // out, which is what GLSL does for `inout`.
                                let tmp = s.ctx.Fresh()
                                s.ctx.Hoist(sprintf "var %s: %s = %s;" tmp (tname value.ctype) text)
                                writeBack <- sprintf "%s = %s;" text tmp :: writeBack
                                ["&" + tmp])
                |> List.concat

            let call = sprintf "%s(%s)" (Keywords.sanitize f.name) (String.concat ", " argTexts)

            match List.rev writeBack with
            | [] -> call
            | writeBack ->
                let result =
                    if f.returnType = CType.CVoid then
                        s.ctx.Hoist(call + ";")
                        ""
                    else
                        let r = s.ctx.Fresh()
                        s.ctx.Hoist(sprintf "let %s = %s;" r call)
                        r
                for w in writeBack do s.ctx.Hoist w
                result

        | CReadInput(kind, t, name, index) ->
            let indexed (target : string) =
                match index with
                | Some i -> sprintf "%s[%s]" target (emitExpr s i)
                | None -> target

            match kind with
            | ParameterKind.Input ->
                match Map.tryFind name s.inputExpr with
                | Some e -> indexed e
                | None -> failwithf "[WGSL] unknown input '%s'" name

            | ParameterKind.Output ->
                match Map.tryFind name s.outputExpr with
                | Some (Some (e, _)) -> indexed e
                | Some None -> unsupported "the output '%s' does not exist in WebGPU and cannot be read" name
                | None -> failwithf "[WGSL] unknown output '%s'" name

            | ParameterKind.Uniform ->
                if isSamplerType t then
                    failwithf "[WGSL] internal error: sampler '%s' used as a value" name

                let layout = s.ctx.Layout
                match Map.tryFind name layout.uniformExpr with
                | Some e -> indexed e
                | None ->
                    match Map.tryFind name layout.storageExpr with
                    | Some e -> indexed e
                    | None ->
                        let available =
                            (layout.uniformExpr |> Map.toList |> List.map fst) @ (layout.storageExpr |> Map.toList |> List.map fst)
                            |> String.concat ", "
                        failwithf "[WGSL] unknown uniform '%s' (available: %s)" name available

            | k -> unsupported "parameters of kind %A are not available in WGSL" k

        | CCallIntrinsic(ret, f, args) -> emitIntrinsic s ret f args

        | CConditional(t, cond, i, e) ->
            let cond = emitExpr s cond
            let (it, ipre) = s.ctx.Capture(fun () -> emitExpr s i)
            let (et, epre) = s.ctx.Capture(fun () -> emitExpr s e)
            let ty = wty t

            let selectable = (match ty with Scalar _ | Vector _ -> true | _ -> false)

            // `select` evaluates both operands, so it is only used when that
            // cannot be observed. Everything else becomes an if/else.
            if selectable && List.isEmpty ipre && List.isEmpty epre && not (Analysis.hasCall i) && not (Analysis.hasCall e) then
                sprintf "select(%s, %s, %s)" et it cond
            else
                let tmp = s.ctx.Fresh()
                let branch (pre : list<string>) (value : string) =
                    pre @ [ sprintf "%s = %s;" tmp value ] |> String.concat "\n" |> indent
                s.ctx.Hoist(sprintf "var %s: %s;" tmp (WGSLType.name ty))
                s.ctx.Hoist(sprintf "if (%s) {\n%s\n} else {\n%s\n}" cond (branch ipre it) (branch epre et))
                tmp

        | CNeg(_, v) -> sprintf "(-%s)" (emitExpr s v)
        | CNot(_, v) -> sprintf "(!%s)" (emitExpr s v)

        | CAdd(_, l, r) -> binary s "+" l r
        | CSub(_, l, r) -> binary s "-" l r
        | CMul(_, l, r) -> binary s "*" l r
        | CDiv(_, l, r) -> binary s "/" l r

        | CMod(t, l, r) ->
            match wty t with
            | ty when isInt ty -> binary s "%" l r
            | _ ->
                // Same result as the GLSL backend: `mod` is floored, whereas
                // the WGSL `%` operator truncates.
                match emitArgs s [l; r] with
                | [l; r] ->
                    let l = once s l
                    let r = once s r
                    sprintf "(%s - %s * floor(%s / %s))" l r l r
                | _ -> failwith "unreachable"

        | CMulMatMat(_, l, r) | CMulMatVec(_, l, r) | CMulVecMat(_, l, r) ->
            // FShade matrices are row-major and are uploaded as they are, so
            // WGSL sees the transposed matrix and the operands swap.
            match emitArgs s [l; r] with
            | [l; r] -> sprintf "(%s * %s)" r l
            | _ -> failwith "unreachable"

        | CMatrixElement(_, m, r, c) ->
            match emitArgs s [m; r; c] with
            | [m; r; c] -> sprintf "%s[%s][%s]" m r c
            | _ -> failwith "unreachable"

        | CConvertMatrix(t, m) ->
            match wty t, wty m.ctype with
            | Matrix(tc, tr), Matrix(fc, fr) ->
                if (tc, tr) = (fc, fr) then emitExpr s m
                else sprintf "%s(%s)" (matrixConvertHelper s (fc, fr) (tc, tr)) (emitExpr s m)
            | a, b -> failwithf "[WGSL] invalid matrix conversion from %A to %A" b a

        | CTranspose(_, m) -> sprintf "transpose(%s)" (emitExpr s m)

        | CDot(_, l, r) -> call s "dot" [l; r]
        | CCross(_, l, r) -> call s "cross" [l; r]

        | CVecSwizzle(_, v, comps) -> sprintf "%s.%s" (emitExpr s v) (swizzle comps)
        | CVecItem(_, v, i) ->
            match emitArgs s [v; i] with
            | [v; i] -> sprintf "%s[%s]" v i
            | _ -> failwith "unreachable"

        | CNewVector(t, components) ->
            let ty = wty t
            let elem = scalarOf ty |> Option.get
            let texts = emitArgs s components
            let dim = (match ty with Vector(d, _) -> d | _ -> 1)
            match components, texts with
            | [ c ], [ text ] when (match wty c.ctype with Vector(d, _) -> d > dim | _ -> false) ->
                // a larger vector is truncated
                let ct = wty c.ctype
                let text = sprintf "%s.%s" text ("xyzw".Substring(0, dim))
                conv ty (Vector(dim, scalarOf ct |> Option.get)) text
            | _ ->
                let args =
                    (components, texts) ||> List.map2 (fun c text ->
                        let ct = wty c.ctype
                        conv (withScalar elem ct) ct text)
                sprintf "%s(%s)" (WGSLType.name ty) (String.concat ", " args)

        | CNewMatrix(t, elements) ->
            match wty t with
            | Matrix(cols, rows) ->
                match elements with
                | [ m ] when (match wty m.ctype with Matrix _ -> true | _ -> false) ->
                    emitExpr s (CConvertMatrix(t, m))
                | _ ->
                let ty = wty t
                let f32 = Scalar WGSLScalar.F32
                let texts =
                    (elements, emitArgs s elements) ||> List.map2 (fun e text -> conv f32 (wty e.ctype) text)
                match texts with
                | [ single ] when cols * rows > 1 ->
                    // a single value fills the diagonal
                    let v = once s single
                    let elems = List.init (cols * rows) (fun i -> if i / rows = i % rows then v else "0.0")
                    sprintf "%s(%s)" (WGSLType.name ty) (String.concat ", " elems)
                | _ ->
                    // The elements are given row by row, and a WGSL column
                    // holds a row of the matrix.
                    sprintf "%s(%s)" (WGSLType.name ty) (String.concat ", " texts)
            | ty -> failwithf "[WGSL] invalid matrix type %A" ty

        | CMatrixFromRows(t, rows) ->
            sprintf "%s(%s)" (tname t) (emitArgs s rows |> String.concat ", ")

        | CMatrixFromCols(t, cols) ->
            match wty t with
            | Matrix(c, r) ->
                sprintf "transpose(mat%dx%d<f32>(%s))" r c (emitArgs s cols |> String.concat ", ")
            | ty -> failwithf "[WGSL] invalid matrix type %A" ty

        | CMatrixRow(_, m, row) ->
            match emitArgs s [m; row] with
            | [m; row] -> sprintf "%s[%s]" m row
            | _ -> failwith "unreachable"

        | CMatrixCol(_, m, col) ->
            match emitArgs s [m; col] with
            | [m; col] -> sprintf "transpose(%s)[%s]" m col
            | _ -> failwith "unreachable"

        | CVecLength(_, v) -> sprintf "length(%s)" (emitExpr s v)

        | CConvert(t, v) ->
            let ty = wty t
            match ty with
            | Scalar _ | Vector _ -> conv ty (wty v.ctype) (emitExpr s v)
            | _ -> unsupported "conversions to %s are not available in WGSL" (WGSLType.name ty)

        | CAnd(l, r) -> shortCircuit s true l r
        | COr(l, r) -> shortCircuit s false l r

        | CBitAnd(_, l, r) -> binary s "&" l r
        | CBitOr(_, l, r) -> binary s "|" l r
        | CBitXor(_, l, r) -> binary s "^" l r
        | CBitNot(_, v) -> sprintf "(~%s)" (emitExpr s v)
        | CLeftShift(_, l, r) -> shift s "<<" l r
        | CRightShift(_, l, r) -> shift s ">>" l r

        | CVecAnyEqual(l, r) -> compare s "any" "==" l r
        | CVecAllNotEqual(l, r) -> compare s "all" "!=" l r
        | CVecAnyLess(l, r) -> compare s "any" "<" l r
        | CVecAllLess(l, r) -> compare s "all" "<" l r
        | CVecAnyLequal(l, r) -> compare s "any" "<=" l r
        | CVecAllLequal(l, r) -> compare s "all" "<=" l r
        | CVecAnyGreater(l, r) -> compare s "any" ">" l r
        | CVecAllGreater(l, r) -> compare s "all" ">" l r
        | CVecAnyGequal(l, r) -> compare s "any" ">=" l r
        | CVecAllGequal(l, r) -> compare s "all" ">=" l r

        | CLess(l, r) -> binary s "<" l r
        | CLequal(l, r) -> binary s "<=" l r
        | CGreater(l, r) -> binary s ">" l r
        | CGequal(l, r) -> binary s ">=" l r
        | CEqual(l, r) -> equality s true l r
        | CNotEqual(l, r) -> equality s false l r

        | CAddressOf(_, target) -> "&" + emitExpr s target

        | CField(_, target, name) -> sprintf "%s.%s" (emitExpr s target) (Keywords.sanitize name)
        | CItem(_, target, index) ->
            match emitArgs s [target; index] with
            | [target; index] -> sprintf "%s[%s]" target index
            | _ -> failwith "unreachable"

        | CNewStruct(t, args) ->
            sprintf "%s(%s)" (tname t) (emitArgs s args |> String.concat ", ")

        | CDebugPrintf _ ->
            unsupported "Debug.Printf is not available in WGSL"

    /// Emits the operands of an expression in order. When a later operand
    /// hoists statements, earlier operands with side effects are evaluated
    /// into temporaries first so that the evaluation order is preserved.
    and emitArgs (s : Scope) (args : list<CExpr>) : list<string> =
        let emitted = args |> List.map (fun a -> a, s.ctx.Capture(fun () -> emitExpr s a))

        let lastHoisting =
            emitted |> List.tryFindIndexBack (fun (_, (_, pre)) -> not (List.isEmpty pre)) |> Option.defaultValue -1

        emitted |> List.mapi (fun i (arg, (text, pre)) ->
            for p in pre do s.ctx.Hoist p
            if i < lastHoisting && Analysis.hasCall arg then
                let t = s.ctx.Fresh()
                s.ctx.Hoist(sprintf "let %s = %s;" t text)
                t
            else
                text)

    and private binary (s : Scope) (op : string) (l : CExpr) (r : CExpr) =
        match emitArgs s [l; r] with
        | [l; r] -> sprintf "(%s %s %s)" l op r
        | _ -> failwith "unreachable"

    and private call (s : Scope) (name : string) (args : list<CExpr>) =
        sprintf "%s(%s)" name (emitArgs s args |> String.concat ", ")

    and private compare (s : Scope) (reduce : string) (op : string) (l : CExpr) (r : CExpr) =
        match emitArgs s [l; r] with
        | [l; r] -> sprintf "%s(%s %s %s)" reduce l op r
        | _ -> failwith "unreachable"

    /// WGSL compares vectors component-wise and has no matrix comparison.
    and private equality (s : Scope) (equal : bool) (l : CExpr) (r : CExpr) =
        match wty l.ctype with
        | Vector _ ->
            if equal then compare s "all" "==" l r
            else compare s "any" "!=" l r
        | Matrix(cols, rows) ->
            let text = call s (matrixEqualHelper s (cols, rows)) [l; r]
            if equal then text else sprintf "(!%s)" text
        | Struct _ | Array _ ->
            unsupported "structs and arrays cannot be compared in WGSL"
        | _ ->
            binary s (if equal then "==" else "!=") l r

    /// The shift amount has to be unsigned in WGSL.
    and private shift (s : Scope) (op : string) (l : CExpr) (r : CExpr) =
        match emitArgs s [l; r] with
        | [lt; rt] ->
            let amount = withScalar WGSLScalar.U32 (wty l.ctype)
            sprintf "(%s %s %s)" lt op (conv amount (wty r.ctype) rt)
        | _ -> failwith "unreachable"

    /// `&&` and `||`: when the right operand needs statements, they must only
    /// run if the left operand does not decide the result.
    and private shortCircuit (s : Scope) (isAnd : bool) (l : CExpr) (r : CExpr) =
        let lt = emitExpr s l
        let (rt, rpre) = s.ctx.Capture(fun () -> emitExpr s r)
        if List.isEmpty rpre then
            sprintf "(%s %s %s)" lt (if isAnd then "&&" else "||") rt
        else
            let tmp = s.ctx.Fresh()
            let body = rpre @ [ sprintf "%s = %s;" tmp rt ] |> String.concat "\n" |> indent
            s.ctx.Hoist(sprintf "var %s: bool = %s;" tmp lt)
            s.ctx.Hoist(sprintf "if (%s%s) {\n%s\n}" (if isAnd then "" else "!") tmp body)
            tmp

    /// The texture and sampler variables of an FShade sampler.
    and samplerPair (s : Scope) (e : CExpr) : string * string =
        match e with
        | CReadInput(ParameterKind.Uniform, _, name, None) ->
            match Map.tryFind name s.ctx.Layout.samplerExpr with
            | Some pair -> pair
            | None -> failwithf "[WGSL] unknown sampler '%s'" name
        | CVar v ->
            // sampler parameters are passed as a texture and a sampler
            Layout.textureVar v.name, Layout.samplerVar v.name
        | CReadInput(ParameterKind.Uniform, _, name, Some _) ->
            unsupported "'%s' is an array of samplers: WebGPU has no arrays of bindings" name
        | CItem _ ->
            unsupported "arrays of samplers are not available in WebGPU"
        | e ->
            unsupported "this use of a sampler cannot be expressed in WGSL (%A)" e

    // -- intrinsics -----------------------------------------------------------

    and private emitIntrinsic (s : Scope) (ret : CType) (f : CIntrinsic) (args : CExpr[]) : string =
        match f.tag with
        | :? WGSLTextureCall as c ->
            emitTextureCall s ret c args

        | :? string as format ->
            // [<WGSLIntrinsic("...")>]
            let emitted = emitArgs s (Array.toList args) |> List.toArray
            Regex.Replace(format, @"\{(\d+)\}", MatchEvaluator(fun m ->
                let i = int m.Groups.[1].Value
                if i < emitted.Length then emitted.[i] else m.Value))

        | null when not (isNull f.intrinsicName) ->
            emitOperation s ret f.intrinsicName (Array.toList args)

        | tag ->
            failwithf "[WGSL] invalid intrinsic %A" tag

    and private emitOperation (s : Scope) (ret : CType) (name : string) (args : list<CExpr>) : string =
        let texts = emitArgs s args
        let types = args |> List.map (fun a -> wty a.ctype)
        let rt = wty ret
        let arg i = List.item i texts
        let argType i = List.item i types

        let requireCompute () =
            if not s.ctx.Compute then unsupported "%s is only available in compute shaders" name

        /// Converts the natural result of the operation to the expected type.
        let result (natural : WGSLType) (text : string) =
            if natural = rt || not (isNumeric rt) then text
            elif isFloat natural && isInt rt then conv rt natural (sprintf "round(%s)" text)
            else conv rt natural text

        /// Float-only functions: all arguments are converted to floats of the
        /// widest shape.
        let floatFn (wgslName : string) =
            let w = withScalar WGSLScalar.F32 (widest types)
            let args = (types, texts) ||> List.map2 (conv w)
            result w (sprintf "%s(%s)" wgslName (String.concat ", " args))

        /// Functions that work on any numeric type: all arguments are
        /// converted to the result type.
        let sameTypeFn (wgslName : string) =
            let t = if isNumeric rt then rt else widest types
            let args = (types, texts) ||> List.map2 (conv t)
            sprintf "%s(%s)" wgslName (String.concat ", " args)

        let bitTest (cmp : string) (pattern : string) =
            let w = withScalar WGSLScalar.F32 (argType 0)
            let u = withScalar WGSLScalar.U32 w
            let un = WGSLType.name u
            sprintf "((bitcast<%s>(%s) & %s(0x7fffffffu)) %s %s(%s))" un (conv w (argType 0) (arg 0)) un cmp un pattern

        match name with
        | "degrees" | "radians" | "sin" | "cos" | "tan" | "asin" | "acos" | "sinh" | "cosh" | "tanh"
        | "asinh" | "acosh" | "atanh" | "exp" | "exp2" | "log" | "log2" | "sqrt"
        | "floor" | "trunc" | "round" | "ceil" | "fract"
        | "pow" | "step" | "smoothstep" | "fma" | "normalize" | "reflect"
        | "dpdx" | "dpdy" | "dpdxFine" | "dpdyFine" | "dpdxCoarse" | "dpdyCoarse" ->
            floatFn name

        | "atan" ->
            floatFn (if args.Length = 2 then "atan2" else "atan")

        | "cbrt" ->
            let w = withScalar WGSLScalar.F32 (argType 0)
            result w (sprintf "pow(%s, %s(1.0 / 3.0))" (conv w (argType 0) (arg 0)) (WGSLType.name w))

        | "distance" ->
            let w = withScalar WGSLScalar.F32 (widest types)
            let args = (types, texts) ||> List.map2 (conv w)
            result (Scalar WGSLScalar.F32) (sprintf "distance(%s)" (String.concat ", " args))

        | "refract" ->
            let w = withScalar WGSLScalar.F32 (widest [argType 0; argType 1])
            let eta = conv (Scalar WGSLScalar.F32) (argType 2) (arg 2)
            result w (sprintf "refract(%s, %s, %s)" (conv w (argType 0) (arg 0)) (conv w (argType 1) (arg 1)) eta)

        | "mix" ->
            // mix(x, y, a): `a` may be a scalar for vector operands
            let w = withScalar WGSLScalar.F32 (widest [argType 0; argType 1])
            let a = conv (withScalar WGSLScalar.F32 (argType 2)) (argType 2) (arg 2)
            result w (sprintf "mix(%s, %s, %s)" (conv w (argType 0) (arg 0)) (conv w (argType 1) (arg 1)) a)

        | "abs" | "sign" ->
            result (argType 0) (sprintf "%s(%s)" name (arg 0))

        | "min" | "max" | "clamp" ->
            sameTypeFn name

        | "saturate" ->
            let t = argType 0
            if isFloat t then result t (sprintf "saturate(%s)" (arg 0))
            else
                let n = WGSLType.name t
                result t (sprintf "clamp(%s, %s(0), %s(1))" (arg 0) n n)

        | "isnan" -> bitTest ">" "0x7f800000u"
        | "isnan_any" -> sprintf "any(%s)" (bitTest ">" "0x7f800000u")
        | "isnan_all" -> sprintf "all(%s)" (bitTest ">" "0x7f800000u")
        | "isinf" -> bitTest "==" "0x7f800000u"
        | "isinf_any" -> sprintf "any(%s)" (bitTest "==" "0x7f800000u")
        | "isinf_all" -> sprintf "all(%s)" (bitTest "==" "0x7f800000u")

        | "determinant" ->
            sprintf "determinant(%s)" (arg 0)

        | "inverse" ->
            match argType 0 with
            | Matrix(c, r) when c = r -> sprintf "%s(%s)" (inverseHelper s c) (arg 0)
            | t -> unsupported "only square matrices can be inverted (%s)" (WGSLType.name t)

        | "extractBits" ->
            let u32 = Scalar WGSLScalar.U32
            sprintf "extractBits(%s, %s, %s)" (arg 0) (conv u32 (argType 1) (arg 1)) (conv u32 (argType 2) (arg 2))

        | "insertBits" ->
            let u32 = Scalar WGSLScalar.U32
            sprintf "insertBits(%s, %s, %s, %s)" (arg 0) (conv (argType 0) (argType 1) (arg 1)) (conv u32 (argType 2) (arg 2)) (conv u32 (argType 3) (arg 3))

        | "reverseBits" | "countOneBits" | "firstLeadingBit" | "firstTrailingBit" ->
            result (argType 0) (sprintf "%s(%s)" name (arg 0))

        | "floatBitsToInt" | "floatBitsToUint" | "intBitsToFloat" | "uintBitsToFloat" ->
            sprintf "bitcast<%s>(%s)" (WGSLType.name rt) (arg 0)

        | "pack2x16unorm" | "pack2x16snorm" | "pack4x8unorm" | "pack4x8snorm"
        | "unpack2x16unorm" | "unpack2x16snorm" | "unpack4x8unorm" | "unpack4x8snorm" ->
            sprintf "%s(%s)" name (arg 0)

        | "discard" ->
            failwith "[WGSL] internal error: discard is a statement"

        | "workgroupBarrier" ->
            requireCompute ()
            "workgroupBarrier()"

        | "globalInvocationId" -> requireCompute (); "vec3<i32>(wgsl_global_id)"
        | "localInvocationId" -> requireCompute (); "vec3<i32>(wgsl_local_id)"
        | "workgroupId" -> requireCompute (); "vec3<i32>(wgsl_workgroup_id)"
        | "numWorkgroups" -> requireCompute (); "vec3<i32>(wgsl_num_workgroups)"
        | "localInvocationIndex" -> requireCompute (); "i32(wgsl_local_index)"
        | "workgroupSize" -> requireCompute (); "wgsl_workgroup_size"

        | "atomicAdd" | "atomicMin" | "atomicMax" | "atomicAnd" | "atomicOr" | "atomicXor"
        | "atomicExchange" | "atomicCompSwap" ->
            unsupported "atomic operations are not supported by the WGSL backend"

        | "unsupported:geometry" ->
            unsupported "WebGPU has no geometry shader stage"

        | "unsupported:raytracing" ->
            unsupported "WebGPU has no raytracing pipeline"

        | name ->
            failwithf "[WGSL] unknown intrinsic '%s'" name

    and private emitTextureCall (s : Scope) (ret : CType) (c : WGSLTextureCall) (args : CExpr[]) : string =
        let t = c.texture
        let tex, sam = samplerPair s args.[0]

        let rest = Array.toList args.[1..]
        let texts = emitArgs s rest
        let mutable remaining = List.zip rest texts

        let pop () =
            match remaining with
            | h :: t -> remaining <- t; h
            | [] -> failwithf "[WGSL] missing argument for %s" c.name

        let tryPop () =
            match remaining with
            | h :: t -> remaining <- t; Some h
            | [] -> None

        let i32 (e : CExpr, text : string) = conv (Scalar WGSLScalar.I32) (wty e.ctype) text
        let f32 (e : CExpr, text : string) = conv (Scalar WGSLScalar.F32) (wty e.ctype) text

        let noShadow (what : string) =
            if t.isShadow then unsupported "%s is not available for shadow samplers in WGSL" what

        let fn (name : string) (args : list<string>) =
            sprintf "%s(%s)" name (String.concat ", " args)

        /// coordinate, array layer and depth reference
        let coords () =
            let coord = snd (pop ())
            let slice = if t.isArray then [ i32 (pop ()) ] else []
            let cmp = if t.isShadow then Some (snd (pop ())) else None
            coord :: slice, cmp

        /// Implicit derivatives only exist in fragment shaders; everywhere
        /// else the base level is sampled (like GLSL does).
        let implicitLod () =
            match s.implicitLod with
            | Some v -> v
            | None ->
                unsupported "a function that samples a texture with implicit derivatives (%s) is used by fragment and non-fragment stages; use SampleLevel instead" c.name

        match c.name with
        | "Sample" | "SampleOffset" | "SampleLevel" | "SampleLevelOffset" | "SampleGrad" when t.sampleType <> WGSLScalar.F32 ->
            unsupported "integer textures cannot be sampled in WGSL (%s): use Read or the indexer instead" c.name

        | "get_Size" | "GetSize" ->
            let level =
                if c.name = "GetSize" && not t.isMS then [ i32 (pop ()) ] else []
            let dims = fn "textureDimensions" (tex :: level)
            let rt = wty ret
            if t.isArray then
                // like GLSL, the last component is the number of layers
                let n = (match rt with Vector(d, _) -> d - 1 | _ -> 1)
                let dimsType = if n = 1 then Scalar WGSLScalar.I32 else Vector(n, WGSLScalar.I32)
                sprintf "%s(%s(%s), i32(textureNumLayers(%s)))" (WGSLType.name rt) (WGSLType.name dimsType) dims tex
            else
                sprintf "%s(%s)" (WGSLType.name rt) dims

        | "get_MipMapLevels" ->
            if t.isMS then "1" else sprintf "i32(textureNumLevels(%s))" tex

        | "get_Samples" ->
            sprintf "i32(textureNumSamples(%s))" tex

        | "Sample" | "SampleOffset" ->
            let coords, cmp = coords ()
            let offset = if c.name = "SampleOffset" then [ snd (pop ()) ] else []
            let bias = tryPop () |> Option.map f32
            match cmp with
            | Some cmp ->
                if Option.isSome bias then noShadow "a LOD bias"
                if implicitLod () then fn "textureSampleCompare" ([tex; sam] @ coords @ [cmp] @ offset)
                else fn "textureSampleCompareLevel" ([tex; sam] @ coords @ [cmp] @ offset)
            | None ->
                if implicitLod () then
                    match bias with
                    | Some bias -> fn "textureSampleBias" ([tex; sam] @ coords @ [bias] @ offset)
                    | None -> fn "textureSample" ([tex; sam] @ coords @ offset)
                else
                    fn "textureSampleLevel" ([tex; sam] @ coords @ ["0.0"] @ offset)

        | "SampleLevel" | "SampleLevelOffset" ->
            let coords, cmp = coords ()
            let (levelExpr, level) = pop ()
            let offset = if c.name = "SampleLevelOffset" then [ snd (pop ()) ] else []
            match cmp with
            | Some cmp ->
                match levelExpr with
                | CValue(_, (CLiteral.CIntegral 0L | CLiteral.CFractional 0.0)) ->
                    fn "textureSampleCompareLevel" ([tex; sam] @ coords @ [cmp] @ offset)
                | _ ->
                    unsupported "shadow samplers can only be sampled at level 0 in WGSL"
            | None ->
                fn "textureSampleLevel" ([tex; sam] @ coords @ [f32 (levelExpr, level)] @ offset)

        | "SampleGrad" ->
            noShadow "SampleGrad"
            let coords, _ = coords ()
            let ddx = snd (pop ())
            let ddy = snd (pop ())
            fn "textureSampleGrad" ([tex; sam] @ coords @ [ddx; ddy])

        | "Gather" | "GatherOffset" ->
            let coords, cmp = coords ()
            let offset = if c.name = "GatherOffset" then [ snd (pop ()) ] else []
            match cmp with
            | Some cmp -> fn "textureGatherCompare" ([tex; sam] @ coords @ [cmp] @ offset)
            | None ->
                let comp = tryPop () |> Option.map snd |> Option.defaultValue "0"
                fn "textureGather" ([comp; tex; sam] @ coords @ offset)

        | "Read" | "get_Item" ->
            let coord = snd (pop ())
            let slice = if t.isArray then [ i32 (pop ()) ] else []
            // mip level, or sample index for multisampled textures
            let level = tryPop () |> Option.map i32 |> Option.defaultValue "0"
            fn "textureLoad" ([tex; coord] @ slice @ [level])

        | name ->
            unsupported "the sampler function %s has no WGSL equivalent" name

    and emitRExpr (s : Scope) (r : CRExpr) : string =
        match r with
        | CRExpr e -> emitExpr s e
        | CRArray(t, values) ->
            sprintf "%s(%s)" (tname t) (emitArgs s values |> String.concat ", ")

    and emitLExpr (s : Scope) (e : CLExpr) : string =
        match e with
        | CLVar v ->
            let name = Keywords.sanitize v.name
            if Set.contains v.name s.pointers then sprintf "(*%s)" name else name
        | CLField(_, target, name) -> sprintf "%s.%s" (emitLExpr s target) (Keywords.sanitize name)
        | CLItem(_, target, index) -> sprintf "%s[%s]" (emitExpr s target) (emitExpr s index)
        | CLPtr(_, e) -> emitExpr s e
        | CLVecSwizzle(_, target, comps) -> sprintf "%s.%s" (emitLExpr s target) (swizzle comps)
        | CLMatrixElement(_, m, r, c) ->
            sprintf "%s[%s][%s]" (emitLExpr s m) (emitExpr s r) (emitExpr s c)
        | CLInput(kind, t, name, index) ->
            emitExpr s (CReadInput(kind, t, name, index))

    // -- statements -----------------------------------------------------------

    /// Emits a statement together with the statements its expressions hoist.
    let private withHoisted (s : Scope) (emit : unit -> string) =
        let (text, pre) = s.ctx.Capture emit
        pre @ [ text ] |> List.filter (fun l -> l <> "") |> String.concat "\n"

    let private isDiscard (e : CExpr) =
        match e with
        | CCallIntrinsic(_, f, _) -> isNull f.tag && f.intrinsicName = "discard"
        | _ -> false

    let rec emitStatement (s : Scope) (st : CStatement) : string =
        let block (st : CStatement) = indent (emitStatement s st)

        match st with
        | CNop -> ""

        | CDo e ->
            if isDiscard e then
                if s.implicitLod <> Some true then unsupported "discard is only available in fragment shaders"
                "discard;"
            else
                withHoisted s (fun () ->
                    // WGSL has no expression statements, and the results of
                    // builtin functions must not be ignored
                    match e with
                    | CCall _ ->
                        // when the call itself had to be hoisted, only its
                        // (unused) result is left
                        match emitExpr s e with
                        | call when call.EndsWith ")" -> call + ";"
                        | _ -> ""
                    | CCallIntrinsic(CType.CVoid, _, _) -> emitExpr s e + ";"
                    | _ -> sprintf "_ = %s;" (emitExpr s e))

        | CDeclare(v, rhs) ->
            withHoisted s (fun () ->
                let ty = tname v.ctype
                let name = Keywords.sanitize v.name
                match rhs with
                | Some r -> sprintf "var %s: %s = %s;" name ty (emitRExpr s r)
                | None -> sprintf "var %s: %s;" name ty)

        | CWrite(lhs, value) ->
            withHoisted s (fun () ->
                let l = emitLExpr s lhs
                sprintf "%s = %s;" l (emitExpr s value))

        | CIncrement(_, v) ->
            // `++` and `--` only exist for integers
            withHoisted s (fun () ->
                if (match wty v.ctype with Scalar (WGSLScalar.I32 | WGSLScalar.U32) -> true | _ -> false) then sprintf "%s++;" (emitLExpr s v)
                else sprintf "%s += 1.0;" (emitLExpr s v))

        | CDecrement(_, v) ->
            withHoisted s (fun () ->
                if (match wty v.ctype with Scalar (WGSLScalar.I32 | WGSLScalar.U32) -> true | _ -> false) then sprintf "%s--;" (emitLExpr s v)
                else sprintf "%s -= 1.0;" (emitLExpr s v))

        | CSequential statements ->
            statements |> List.map (emitStatement s) |> List.filter (fun s -> s <> "") |> String.concat "\n"

        | CIsolated statements ->
            let inner = statements |> List.map (emitStatement s) |> List.filter (fun s -> s <> "") |> String.concat "\n"
            sprintf "{\n%s\n}" (indent inner)

        | CReturn ->
            match s.outputVar with
            | Some o -> sprintf "return %s;" o
            | None -> "return;"

        | CReturnValue v ->
            withHoisted s (fun () -> sprintf "return %s;" (emitExpr s v))

        | CWriteOutput(name, index, value) ->
            withHoisted s (fun () ->
                match Map.tryFind name s.outputExpr with
                | Some (Some (target, targetType)) ->
                    match index, value with
                    | None, CRExpr e ->
                        let text = emitExpr s e
                        let valueType = wty e.ctype
                        let text =
                            match targetType, valueType with
                            | (Scalar _ | Vector _), (Scalar _ | Vector _) -> conv targetType valueType text
                            | _ -> text
                        sprintf "%s = %s;" target text
                    | None, CRArray(_, values) ->
                        emitArgs s values |> List.mapi (fun i v -> sprintf "%s[%d] = %s;" target i v) |> String.concat "\n"
                    | Some _, _ ->
                        unsupported "indexed outputs (arrays of varyings) are not available in WGSL"
                | Some None ->
                    // the output does not exist in WebGPU: evaluate and drop it
                    match value with
                    | CRExpr e -> sprintf "_ = %s;" (emitExpr s e)
                    | CRArray(_, values) -> emitArgs s values |> List.map (sprintf "_ = %s;") |> String.concat "\n"
                | None ->
                    failwithf "[WGSL] unknown output semantic '%s'" name)

        | CBreak -> "break;"
        | CContinue -> "continue;"

        | CFor(init, cond, step, body) ->
            let init = emitStatement s init
            let (cond, condPre) = s.ctx.Capture(fun () -> emitExpr s cond)
            let stepText = emitStatement s step
            let body = block body

            let inlineHeader =
                List.isEmpty condPre && not (init.Contains "\n") && not (stepText.Contains "\n")

            if inlineHeader then
                sprintf "for (%s; %s; %s) {\n%s\n}" (init.TrimEnd ';') cond (stepText.TrimEnd ';') body
            else
                // general form: a loop with the condition at the top and the
                // step in the `continuing` block (so `continue` still runs it)
                let test = condPre @ [ sprintf "if (!(%s)) { break; }" cond ] |> String.concat "\n"
                let continuing = if stepText = "" then "" else sprintf "\n    continuing {\n%s\n    }" (indent (indent stepText))
                let loop = sprintf "loop {\n%s\n%s%s\n}" (indent test) body continuing
                sprintf "{\n%s\n}" (indent ([ init; loop ] |> List.filter (fun l -> l <> "") |> String.concat "\n"))

        | CWhile(guard, body) ->
            let (guard, pre) = s.ctx.Capture(fun () -> emitExpr s guard)
            if List.isEmpty pre then
                sprintf "while (%s) {\n%s\n}" guard (block body)
            else
                let test = pre @ [ sprintf "if (!(%s)) { break; }" guard ] |> String.concat "\n"
                sprintf "loop {\n%s\n%s\n}" (indent test) (block body)

        | CDoWhile(guard, body) ->
            // the guard lives in the `continuing` block so that `continue`
            // evaluates it as well
            let (guard, pre) = s.ctx.Capture(fun () -> emitExpr s guard)
            let test = pre @ [ sprintf "break if (!(%s));" guard ] |> String.concat "\n"
            sprintf "loop {\n%s\n    continuing {\n%s\n    }\n}" (block body) (indent (indent test))

        | CIfThenElse(cond, i, CNop) ->
            withHoisted s (fun () -> sprintf "if (%s) {\n%s\n}" (emitExpr s cond) (block i))

        | CIfThenElse(cond, CNop, e) ->
            withHoisted s (fun () -> sprintf "if (!(%s)) {\n%s\n}" (emitExpr s cond) (block e))

        | CIfThenElse(cond, i, e) ->
            withHoisted s (fun () -> sprintf "if (%s) {\n%s\n} else {\n%s\n}" (emitExpr s cond) (block i) (block e))

        | CSwitch(value, cases) ->
            withHoisted s (fun () ->
                let unsigned = (match value.ctype with CType.CInt(false, _) -> true | _ -> false)
                let hasDefault = cases |> Array.exists (fun (lit, _) -> lit = CLiteral.Null)
                let cases =
                    cases
                    |> Array.sortBy (fun (lit, _) -> match lit with CLiteral.Null -> 1 | _ -> 0)
                    |> Array.toList
                    |> List.map (fun (lit, body) ->
                        let label =
                            match lit with
                            | CLiteral.Null -> "default"
                            | CLiteral.CIntegral v -> if unsigned then sprintf "case %du" v else sprintf "case %d" v
                            | _ -> unsupported "switch cases have to be integers in WGSL (%A)" lit
                        sprintf "%s: {\n%s\n}" label (block body))
                // WGSL requires a default clause
                let cases = if hasDefault then cases else cases @ [ "default: {\n}" ]
                sprintf "switch (%s) {\n%s\n}" (emitExpr s value) (indent (String.concat "\n" cases)))

// ---------------------------------------------------------------------------
// Entry points and module assembly
// ---------------------------------------------------------------------------

module internal Assemble =

    type private Builtin =
        {
            attribute : string
            wgslType  : WGSLType
        }

    let private u32 = Scalar WGSLScalar.U32

    let private stageOf (e : CEntryDef) =
        e.cDecorations
        |> List.tryPick (function EntryDecoration.Stages s -> Some s.Stage | _ -> None)
        |> Option.defaultValue ShaderStage.Vertex

    /// The WGSL builtin for a semantic. `Some None`: the value does not exist
    /// in WebGPU but can be ignored (outputs only).
    let private builtin (stage : ShaderStage) (kind : ParameterKind) (semantic : string) : option<option<Builtin>> =
        let some attribute wgslType = Some (Some { attribute = attribute; wgslType = wgslType })
        let missing (what : string) : option<option<Builtin>> = unsupported "%s (%s) is not available in WebGPU" what semantic

        match kind, stage, semantic with
        | ParameterKind.Input, ShaderStage.Vertex, "VertexId" -> some "vertex_index" u32
        | ParameterKind.Input, ShaderStage.Vertex, "InstanceId" -> some "instance_index" u32
        | ParameterKind.Input, ShaderStage.Fragment, "FragCoord" -> some "position" (Vector(4, WGSLScalar.F32))
        | ParameterKind.Input, ShaderStage.Fragment, "FrontFacing" -> some "front_facing" (Scalar WGSLScalar.Bool)
        | ParameterKind.Input, ShaderStage.Fragment, "SampleId" -> some "sample_index" u32
        | ParameterKind.Input, ShaderStage.Fragment, "SampleMask" -> some "sample_mask" u32
        | ParameterKind.Input, ShaderStage.Fragment, "PointCoord" -> missing "the point coordinate"
        | ParameterKind.Input, ShaderStage.Fragment, "PrimitiveId" -> missing "the primitive index"
        | ParameterKind.Input, ShaderStage.Fragment, "SamplePosition" -> missing "the sample position"
        | ParameterKind.Input, ShaderStage.Fragment, ("Layer" | "ViewportIndex" | "ClipDistance") -> missing "this builtin"
        | ParameterKind.Output, ShaderStage.Vertex, "Positions" -> some "position" (Vector(4, WGSLScalar.F32))
        // WebGPU always rasterizes points with a size of one pixel
        | ParameterKind.Output, ShaderStage.Vertex, "PointSize" -> Some None
        | ParameterKind.Output, ShaderStage.Vertex, ("ClipDistance" | "Layer" | "ViewportIndex") -> missing "this builtin"
        | ParameterKind.Output, ShaderStage.Fragment, "Depth" -> some "frag_depth" (Scalar WGSLScalar.F32)
        | ParameterKind.Output, ShaderStage.Fragment, "SampleMask" -> some "sample_mask" u32
        | _ -> None

    let private checkVarying (semantic : string) (ty : WGSLType) =
        match ty with
        | Scalar WGSLScalar.Bool | Vector(_, WGSLScalar.Bool) ->
            unsupported "booleans cannot be passed between shader stages in WGSL ('%s')" semantic
        | Scalar _ | Vector _ -> ()
        | ty ->
            unsupported "values of type %s cannot be passed between shader stages in WGSL ('%s')" (WGSLType.name ty) semantic

    let private interpolationOf (p : CEntryParameter) =
        p.cParamDecorations |> Seq.tryPick (function ParameterDecoration.Interpolation m -> Some m | _ -> None)

    /// The `@interpolate` arguments of a varying.
    let private interpolation (ty : WGSLType) (mode : option<InterpolationMode>) =
        let mode = defaultArg mode InterpolationMode.Default
        let isIntegral = (match ty with Scalar (WGSLScalar.I32 | WGSLScalar.U32) | Vector(_, (WGSLScalar.I32 | WGSLScalar.U32)) -> true | _ -> false)

        // integers cannot be interpolated
        if isIntegral || mode.HasFlag InterpolationMode.Flat then Some "flat"
        else
            let kind = if mode.HasFlag InterpolationMode.NoPerspective then "linear" else "perspective"
            let sampling =
                if mode.HasFlag InterpolationMode.Sample then Some "sample"
                elif mode.HasFlag InterpolationMode.Centroid then Some "centroid"
                else None
            match kind, sampling with
            | "perspective", None -> None
            | kind, None -> Some kind
            | kind, Some s -> Some (kind + ", " + s)

    let private alwaysReturns (st : CStatement) =
        let rec go st =
            match st with
            | CReturn | CReturnValue _ -> true
            | CSequential xs | CIsolated xs -> xs |> List.exists go
            | CIfThenElse(_, i, e) -> go i && go e
            | _ -> false
        go st

    /// Information the stages of one module share.
    type private Interface =
        {
            /// semantic -> location of the vertex outputs (when there is a vertex stage)
            mutable vertexOutputs : option<Map<string, int>>
            /// semantic -> interpolation of the varyings between vertex and fragment
            varyings : Map<string, option<InterpolationMode>>
        }

    let private computeBuiltins =
        [
            "wgsl_global_id", "global_invocation_id", "vec3<u32>"
            "wgsl_local_id", "local_invocation_id", "vec3<u32>"
            "wgsl_local_index", "local_invocation_index", "u32"
            "wgsl_workgroup_id", "workgroup_id", "vec3<u32>"
            "wgsl_num_workgroups", "num_workgroups", "vec3<u32>"
        ]

    let private emitEntry (ctx : Context) (iface : Interface) (e : CEntryDef) =
        let stage = stageOf e
        let isCompute = stage = ShaderStage.Compute

        if not isCompute && not e.cArguments.IsEmpty then
            failwith "[WGSL] entry point arguments are only available in compute stages"

        let localSize =
            e.cDecorations
            |> List.tryPick (function EntryDecoration.LocalSize s -> Some s | _ -> None)
            |> Option.defaultValue (V3i(1, 1, 1))

        let entryName =
            let prefix =
                match stage with
                | ShaderStage.Vertex -> "vs"
                | ShaderStage.Fragment -> "fs"
                | ShaderStage.Compute -> "cs"
                | s -> failwithf "[WGSL] no entry prefix for stage %A" s
            prefix + "_" + Keywords.sanitize e.cEntryName

        let inVar = "wgsl_in"
        let outVar = "wgsl_out"

        let varyingInterpolation (p : CEntryParameter) (ty : WGSLType) =
            let mode =
                match Map.tryFind p.cParamSemantic iface.varyings with
                | Some m -> m
                | None -> interpolationOf p
            interpolation ty mode

        // ---- inputs ----
        let mutable location = 0
        let inputs =
            e.cInputs |> List.map (fun p ->
                let semantic = p.cParamSemantic
                let field = Keywords.sanitize p.cParamName
                let ty = WGSLType.ofCType p.cParamType
                match builtin stage ParameterKind.Input semantic with
                | Some (Some b) ->
                    let read =
                        let raw = inVar + "." + field
                        match b.wgslType, ty with
                        | bt, ty when bt = ty -> raw
                        | (Scalar _ | Vector _), (Scalar _ | Vector _) -> sprintf "%s(%s)" (WGSLType.name ty) raw
                        | _ -> unsupported "the builtin '%s' cannot be read as %s" semantic (WGSLType.name ty)
                    let attr =
                        { name = field; semantic = semantic; location = -1; typeName = WGSLType.name b.wgslType; ctype = p.cParamType; interpolation = None }
                    attr, sprintf "@builtin(%s)" b.attribute, read
                | _ ->
                    checkVarying semantic ty
                    let loc =
                        match stage, iface.vertexOutputs with
                        | ShaderStage.Fragment, Some outputs ->
                            // The clip-space position is passed to the fragment
                            // shader as an additional varying.
                            let key = if semantic = Intrinsics.Position then Intrinsics.FragmentPosition else semantic
                            match Map.tryFind key outputs with
                            | Some l -> l
                            | None -> unsupported "the fragment shader input '%s' is not written by the vertex shader" semantic
                        | _ ->
                            let l = location
                            location <- location + 1
                            l
                    let interp = if stage = ShaderStage.Fragment then varyingInterpolation p ty else None
                    let attr =
                        { name = field; semantic = semantic; location = loc; typeName = WGSLType.name ty; ctype = p.cParamType; interpolation = interp }
                    let decl =
                        match interp with
                        | Some i -> sprintf "@location(%d) @interpolate(%s)" loc i
                        | None -> sprintf "@location(%d)" loc
                    attr, decl, inVar + "." + field)

        // ---- outputs ----
        let mutable outLocation = 0
        let outputs =
            e.cOutputs |> List.map (fun p ->
                let semantic = p.cParamSemantic
                let field = Keywords.sanitize p.cParamName
                let ty = WGSLType.ofCType p.cParamType
                match builtin stage ParameterKind.Output semantic with
                | Some (Some b) ->
                    let attr =
                        { name = field; semantic = semantic; location = -1; typeName = WGSLType.name b.wgslType; ctype = p.cParamType; interpolation = None }
                    semantic, Some (attr, sprintf "@builtin(%s)" b.attribute, b.wgslType)
                | Some None ->
                    semantic, None
                | None ->
                    checkVarying semantic ty
                    let loc =
                        match stage with
                        | ShaderStage.Fragment ->
                            p.cParamDecorations
                            |> Seq.tryPick (function ParameterDecoration.Slot s -> Some s | _ -> None)
                            |> Option.defaultValue outLocation
                        | _ -> outLocation
                    outLocation <- max (loc + 1) outLocation
                    let interp = if stage = ShaderStage.Vertex then varyingInterpolation p ty else None
                    let attr =
                        { name = field; semantic = semantic; location = loc; typeName = WGSLType.name ty; ctype = p.cParamType; interpolation = interp }
                    let decl =
                        match interp with
                        | Some i -> sprintf "@location(%d) @interpolate(%s)" loc i
                        | None -> sprintf "@location(%d)" loc
                    semantic, Some (attr, decl, ty))

        if stage = ShaderStage.Vertex then
            iface.vertexOutputs <-
                outputs
                |> List.choose (fun (semantic, o) ->
                    match o with
                    | Some (attr, _, _) when attr.location >= 0 -> Some (semantic, attr.location)
                    | _ -> None)
                |> Map.ofList
                |> Some

        let declaredOutputs = outputs |> List.choose snd

        let scope =
            {
                ctx         = ctx
                implicitLod = Some (stage = ShaderStage.Fragment)
                inputExpr   = inputs |> List.map (fun (attr, _, read) -> attr.semantic, read) |> Map.ofList
                outputExpr  =
                    outputs
                    |> List.map (fun (semantic, o) ->
                        semantic, o |> Option.map (fun (attr, _, ty) -> outVar + "." + attr.name, ty))
                    |> Map.ofList
                outputVar   = if declaredOutputs.IsEmpty then None else Some outVar
                pointers    = Set.empty
                valueParams = Set.empty
            }

        let body = Emit.emitStatement scope e.cBody

        let inStructName = entryName + "_input"
        let outStructName = entryName + "_output"

        let text = StringBuilder()

        if not inputs.IsEmpty then
            text.AppendLine(sprintf "struct %s {" inStructName) |> ignore
            for (attr, decl, _) in inputs do
                text.AppendLine(sprintf "    %s %s: %s," decl attr.name attr.typeName) |> ignore
            text.AppendLine "};" |> ignore
            text.AppendLine() |> ignore

        if not declaredOutputs.IsEmpty then
            text.AppendLine(sprintf "struct %s {" outStructName) |> ignore
            for (attr, decl, _) in declaredOutputs do
                text.AppendLine(sprintf "    %s %s: %s," decl attr.name attr.typeName) |> ignore
            text.AppendLine "};" |> ignore
            text.AppendLine() |> ignore

        let bodyText =
            if isCompute then
                // WGSL exposes the compute builtins as entry-point parameters.
                // They are copied to module-level `var<private>` globals so
                // that helper functions can read them as well.
                let prologue =
                    computeBuiltins
                    |> List.map (fun (g, _, _) -> sprintf "%s = %s_in;" g g)
                    |> String.concat "\n"
                if body = "" then prologue else prologue + "\n" + body
            else
                match scope.outputVar with
                | Some o ->
                    let decl = sprintf "var %s: %s;" o outStructName
                    [
                        decl
                        body
                        (if alwaysReturns e.cBody then "" else sprintf "return %s;" o)
                    ]
                    |> List.filter (fun l -> l <> "")
                    |> String.concat "\n"
                | None -> body

        let param =
            if isCompute then
                computeBuiltins
                |> List.map (fun (g, b, t) -> sprintf "@builtin(%s) %s_in: %s" b g t)
                |> String.concat ", "
                |> sprintf "(%s)"
            elif inputs.IsEmpty then "()"
            else sprintf "(%s: %s)" inVar inStructName

        let ret =
            if isCompute || declaredOutputs.IsEmpty then ""
            else sprintf " -> %s" outStructName

        match stage with
        | ShaderStage.Vertex -> text.AppendLine "@vertex" |> ignore
        | ShaderStage.Fragment -> text.AppendLine "@fragment" |> ignore
        | ShaderStage.Compute ->
            text.AppendLine "@compute" |> ignore
            text.AppendLine(sprintf "@workgroup_size(%d, %d, %d)" localSize.X localSize.Y localSize.Z) |> ignore
        | s -> failwithf "[WGSL] no entry attribute for stage %A" s

        text.AppendLine(sprintf "fn %s%s%s {" entryName param ret) |> ignore
        if bodyText <> "" then text.AppendLine(Emit.indent bodyText) |> ignore
        text.AppendLine "}" |> ignore

        let info =
            {
                stage   = stage
                entry   = entryName
                inputs  = inputs |> List.map (fun (attr, _, _) -> attr)
                outputs = declaredOutputs |> List.map (fun (attr, _, _) -> attr)
            }

        text.ToString(), info

    let private emitStructDef (name : string, fields : list<CType * string>) =
        let sb = StringBuilder()
        sb.AppendLine(sprintf "struct %s {" (Keywords.sanitize name)) |> ignore
        for (t, n) in fields do
            let ty = WGSLType.ofCType t
            sb.AppendLine(sprintf "    %s%s: %s," (WGSLType.memberAttributes ty) (Keywords.sanitize n) (WGSLType.name ty)) |> ignore
        sb.AppendLine "};" |> ignore
        sb.ToString()

    let private emitUniformBuffer (b : WGSLUniformBuffer) =
        let sb = StringBuilder()
        sb.AppendLine(sprintf "struct %s {" b.name) |> ignore
        for f in b.fields do
            // the attributes of a member precede its name
            let i = f.typeName.LastIndexOf(") ")
            let attributes, ty = if i >= 0 then f.typeName.Substring(0, i + 2), f.typeName.Substring(i + 2) else "", f.typeName
            sb.AppendLine(sprintf "    %s%s: %s," attributes f.name ty) |> ignore
        sb.AppendLine "};" |> ignore
        sb.AppendLine(sprintf "@group(%d) @binding(%d) var<uniform> %s: %s;" b.group b.binding b.varName b.name) |> ignore
        sb.ToString()

    let private isSamplerParameter (p : CParameter) =
        match p.ctype with
        | CType.CIntrinsic { tag = (:? WGSLSamplerType) } -> true
        | _ -> false

    let private emitFunction (ctx : Context) (implicitLod : option<bool>) (signature : CFunctionSignature) (body : CStatement) =
        let pointers =
            signature.parameters
            |> Array.choose (fun p ->
                match p.modifier with
                | CParameterModifier.In -> None
                | _ -> Some p.name)
            |> Set.ofArray

        // Parameters are immutable in WGSL. The ones the function modifies
        // are copied into variables.
        let mutated = Analysis.mutatedVariables body
        let copied =
            signature.parameters
            |> Array.toList
            |> List.filter (fun p -> p.modifier = CParameterModifier.In && Set.contains p.name mutated && not (isSamplerParameter p))

        let isCopied (p : CParameter) = copied |> List.exists (fun c -> c.name = p.name)
        let parameterName (p : CParameter) = "wgsl_p_" + Keywords.sanitize p.name

        let parameters =
            signature.parameters |> Array.toList |> List.collect (fun p ->
                match p.ctype with
                | CType.CIntrinsic { tag = (:? WGSLSamplerType as sam) } ->
                    [
                        sprintf "%s: %s" (Layout.textureVar p.name) (WGSLType.name (WGSLType.Texture sam.texture))
                        sprintf "%s: %s" (Layout.samplerVar p.name) (WGSLType.name (WGSLType.Sampler sam.texture.isShadow))
                    ]
                | _ ->
                    let name = if isCopied p then parameterName p else Keywords.sanitize p.name
                    let ty = WGSLType.name (WGSLType.ofCType p.ctype)
                    match p.modifier with
                    | CParameterModifier.In -> [ sprintf "%s: %s" name ty ]
                    | _ -> [ sprintf "%s: ptr<function, %s>" name ty ])

        let copies =
            copied |> List.map (fun p ->
                sprintf "var %s: %s = %s;" (Keywords.sanitize p.name) (WGSLType.name (WGSLType.ofCType p.ctype)) (parameterName p))

        let scope =
            {
                ctx         = ctx
                implicitLod = implicitLod
                inputExpr   = Map.empty
                outputExpr  = Map.empty
                outputVar   = None
                pointers    = pointers
                valueParams =
                    signature.parameters
                    |> Array.filter (fun p -> p.modifier = CParameterModifier.In && not (isCopied p))
                    |> Array.map (fun p -> p.name)
                    |> Set.ofArray
            }

        let body = copies @ [ Emit.emitStatement scope body ] |> List.filter (fun l -> l <> "") |> String.concat "\n"
        let ret = WGSLType.ofCType signature.returnType
        let retText =
            if ret = WGSLType.Void then "" else sprintf " -> %s" (WGSLType.name ret)

        let sb = StringBuilder()
        sb.AppendLine(sprintf "fn %s(%s)%s {" (Keywords.sanitize signature.name) (String.concat ", " parameters) retText) |> ignore
        if body <> "" then sb.AppendLine(Emit.indent body) |> ignore
        sb.AppendLine "}" |> ignore
        sb.ToString()

    let private emitConstant (ctx : Context) (t : CType) (name : string) (init : CRExpr) =
        let scope =
            {
                ctx         = ctx
                implicitLod = None
                inputExpr   = Map.empty
                outputExpr  = Map.empty
                outputVar   = None
                pointers    = Set.empty
                valueParams = Set.empty
            }
        let (text, pre) = ctx.Capture(fun () -> Emit.emitRExpr scope init)
        if not (List.isEmpty pre) then
            unsupported "the constant '%s' cannot be expressed as a WGSL constant expression" name
        match t with
        | CType.CPointer _ ->
            // the length of the array is given by its initializer
            sprintf "const %s = %s;" (Keywords.sanitize name) text
        | _ ->
            sprintf "const %s: %s = %s;" (Keywords.sanitize name) (WGSLType.name (WGSLType.ofCType t)) text

    let private textureInfos (m : CModule) : Map<string, list<string * SamplerState>> =
        let ofUniforms (uniforms : Map<string, UniformParameter>) =
            uniforms |> Map.choose (fun _ p ->
                match p.uniformValue with
                | UniformValue.Sampler(name, s) -> Some [name, s]
                | UniformValue.SamplerArray arr -> Some (Array.toList arr)
                | _ -> None)

        match m.cuserData with
        | :? (obj * EffectInputLayout) as (_, layout) ->
            layout.Uniforms |> MapExt.toList |> List.map (fun (k, u) -> k, u.Textures) |> Map.ofList
        | :? Effect as e -> ofUniforms e.Uniforms
        | :? ComputeShader as c -> ofUniforms c.csUniforms
        | _ -> Map.empty

    let assemble (config : Config) (m : CModule) : WGSLShader =
        let rec flatten (d : CValueDef) =
            match d with
            | CConditionalDef(_, inner) -> inner |> List.collect flatten
            | d -> [d]

        let values = m.values |> List.collect flatten

        let entries = values |> List.choose (function CEntryDef e -> Some e | _ -> None)
        let computeEntries = entries |> List.filter (fun e -> stageOf e = ShaderStage.Compute)
        let compute = not computeEntries.IsEmpty
        let hasFragment = entries |> List.exists (fun e -> stageOf e = ShaderStage.Fragment)

        let layout = Layout.build config compute (textureInfos m) m.uniforms
        let ctx = Context(layout, compute)

        // ---- which stages reach each function? ----
        let functions =
            values |> List.choose (function CFunctionDef(s, b) -> Some (s.name, b) | _ -> None) |> Map.ofList

        let reachable (body : CStatement) =
            let seen = HashSet<string>()
            let rec visit (body : CStatement) =
                for f in Analysis.calledFunctions body do
                    if seen.Add f then
                        match Map.tryFind f functions with
                        | Some b -> visit b
                        | None -> ()
            visit body
            seen

        let functionStages = Dictionary<string, HashSet<bool>>()
        for e in entries do
            let isFragment = stageOf e = ShaderStage.Fragment
            for f in reachable e.cBody do
                match functionStages.TryGetValue f with
                | (true, set) -> set.Add isFragment |> ignore
                | _ -> functionStages.[f] <- HashSet [ isFragment ]

        // Vertex shaders can only read storage buffers in WebGPU, and a
        // buffer has a single access mode for the whole module.
        let writable = layout.storageBuffers |> List.filter (fun b -> b.access <> "read") |> List.map (fun b -> b.name) |> Set.ofList
        if not (Set.isEmpty writable) then
            for e in entries do
                if stageOf e = ShaderStage.Vertex then
                    let bodies = e.cBody :: (reachable e.cBody |> Seq.choose (fun f -> Map.tryFind f functions) |> Seq.toList)
                    for name in bodies |> List.map Analysis.usedUniforms |> Set.unionMany do
                        match Map.tryFind name layout.storageExpr with
                        | Some v when Set.contains v writable ->
                            unsupported "the storage buffer '%s' is written by the module and used in the vertex shader: vertex shaders can only use read-only storage buffers in WebGPU" name
                        | _ -> ()

        let implicitLodOf (name : string) =
            match functionStages.TryGetValue name with
            | (true, set) when set.Count = 1 -> Some (Seq.head set)
            | (true, _) -> None
            | _ -> Some hasFragment

        // ---- varyings between vertex and fragment ----
        let varyings =
            entries
            |> List.collect (fun e ->
                match stageOf e with
                | ShaderStage.Fragment -> e.cInputs
                | ShaderStage.Vertex -> e.cOutputs
                | _ -> [])
            |> List.groupBy (fun p -> p.cParamSemantic)
            |> List.map (fun (semantic, ps) -> semantic, ps |> List.tryPick interpolationOf)
            |> Map.ofList

        let iface = { vertexOutputs = None; varyings = varyings }

        // ---- declarations ----
        let sb = StringBuilder()

        if hasFragment then
            // GLSL semantics: derivatives in non-uniform control flow are
            // undefined, but not an error.
            sb.AppendLine "diagnostic(off, derivative_uniformity);" |> ignore
            sb.AppendLine() |> ignore

        for t in m.types do
            match t with
            | CStructDef(name, fields) ->
                sb.AppendLine(emitStructDef (name, fields)) |> ignore

        for b in layout.uniformBuffers do
            sb.AppendLine(emitUniformBuffer b) |> ignore

        for b in layout.storageBuffers do
            sb.AppendLine(sprintf "@group(%d) @binding(%d) var<storage, %s> %s: %s;" b.group b.binding b.access b.name b.typeName) |> ignore

        for b in layout.textures do
            sb.AppendLine(sprintf "@group(%d) @binding(%d) var %s: %s;" b.group b.binding b.name b.typeName) |> ignore

        for b in layout.samplers do
            sb.AppendLine(sprintf "@group(%d) @binding(%d) var %s: %s;" b.group b.binding b.name b.typeName) |> ignore

        for w in layout.workgroupVars do
            sb.AppendLine(sprintf "var<workgroup> %s: %s;" w.name w.typeName) |> ignore

        if compute then
            for (name, _, ty) in computeBuiltins do
                sb.AppendLine(sprintf "var<private> %s: %s;" name ty) |> ignore

            let localSize =
                let sizes =
                    computeEntries
                    |> List.choose (fun e ->
                        e.cDecorations |> List.tryPick (function EntryDecoration.LocalSize s -> Some s | _ -> None))
                    |> List.distinct

                match sizes with
                | [] -> V3i.One
                | [s] -> s
                | _ -> unsupported "compute entry points with different workgroup sizes (%A) cannot share one module" sizes

            sb.AppendLine(sprintf "const wgsl_workgroup_size = vec3<i32>(%d, %d, %d);" localSize.X localSize.Y localSize.Z) |> ignore

        if layout.textures.Length + layout.samplers.Length + layout.storageBuffers.Length + layout.workgroupVars.Length > 0 || compute then
            sb.AppendLine() |> ignore

        let mutable stages = []

        // The vertex stage is emitted first: the fragment inputs use the
        // locations of its outputs.
        let ordered =
            let isVertex = function CEntryDef e -> stageOf e = ShaderStage.Vertex | _ -> false
            let isEntry = function CEntryDef _ -> true | _ -> false
            let others, entryDefs = values |> List.partition (isEntry >> not)
            let vertex, rest = entryDefs |> List.partition isVertex
            others @ vertex @ rest

        for v in ordered do
            match v with
            | CConstant(t, name, init) ->
                sb.AppendLine(emitConstant ctx t name init) |> ignore

            | CFunctionDef(signature, body) ->
                sb.AppendLine(emitFunction ctx (implicitLodOf signature.name) signature body) |> ignore

            | CEntryDef e ->
                let text, info = emitEntry ctx iface e
                sb.AppendLine(text) |> ignore
                stages <- info :: stages

            | CConditionalDef _ ->
                failwith "[WGSL] internal error: conditional definition was not flattened"

            | CUniformDef _ ->
                ()

            | CRaytracingDataDef r ->
                if not r.IsEmpty then
                    unsupported "WebGPU has no raytracing pipeline. Use a compute shader with explicit BVH traversal, or compile the effect with the GLSL backend."

        for h in ctx.Helpers do
            sb.AppendLine(h) |> ignore
            sb.AppendLine() |> ignore

        let iface =
            {
                stages         = List.rev stages
                uniformBuffers = layout.uniformBuffers
                storageBuffers = layout.storageBuffers
                textures       = layout.textures
                samplers       = layout.samplers
            }

        { code = sb.ToString().TrimEnd() + "\n"; iface = iface }
