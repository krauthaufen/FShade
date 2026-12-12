namespace FShade.WGSL

open System
open System.Collections.Generic
open System.Globalization
open System.Text
open System.Text.RegularExpressions

open FShade
open FShade.Imperative
open FShade.GLSL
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
        /// texture/sampler uniform name -> WGSL binding variable name
        bindingExpr    : Map<string, string>
        /// True when the module contains a compute entry point. Compute
        /// builtins are only available in that case.
        compute        : bool
        /// workgroup-address-space declarations (`allocateShared`)
        workgroupVars  : WGSLWorkgroupVar list
    }

module internal Layout =

    let rec private isTextureLike (t : CType) =
        match t with
        | CType.CIntrinsic { tag = (:? GLSLTextureLike) } -> true
        | CType.CArray(t, _) -> isTextureLike t
        | CType.CPointer(_, t) -> isTextureLike t
        | _ -> false

    let private lowerFirst (s : string) =
        if s.Length = 0 then "u"
        else string (Char.ToLowerInvariant s.[0]) + s.Substring 1

    let build (config : Config) (compute : bool) (uniforms : CUniform list) : Layout =
        let mutable binding = 0
        let nextBinding () =
            let b = binding
            binding <- binding + 1
            b

        let textureLikes =
            uniforms
            |> List.filter (fun u -> isTextureLike u.cUniformType)
            |> List.sortBy (fun u -> u.cUniformName)

        let storage =
            uniforms
            |> List.filter (fun u -> not (isTextureLike u.cUniformType) && u.cUniformBuffer = Some "StorageBuffer")
            |> List.sortBy (fun u -> u.cUniformName)

        let bufferFields =
            uniforms
            |> List.filter (fun u ->
                not (isTextureLike u.cUniformType)
                && u.cUniformBuffer <> Some "StorageBuffer"
                && u.cUniformBuffer <> Some "SharedMemory")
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
                    failwithf "[WGSL] '%s' uses workgroup memory, which is only available in compute shaders" u.cUniformName

                let ty = WGSLType.ofCType u.cUniformType
                // Workgroup memory must have a static size (no runtime arrays).
                let _ = WGSLType.size ty

                let name = Keywords.sanitize u.cUniformName
                uniformExpr <- Map.add u.cUniformName name uniformExpr
                { name = name; typeName = WGSLType.name ty })

        let uniformBuffers =
            bufferFields |> List.map (fun (scope, fields) ->
                let structName = Keywords.sanitize scope + "Data"
                let sanitizedScope = Keywords.sanitize scope
                let varName =
                    let v = lowerFirst sanitizedScope
                    if v = sanitizedScope then v + "Buf" else v

                let typed = fields |> List.map (fun u -> u, WGSLType.ofCType u.cUniformType)
                for (u, t) in typed do WGSLType.validateUniform u.cUniformName t

                let wfields = typed |> List.map (fun (u, t) -> Keywords.sanitize u.cUniformName, t)
                let laidOut = WGSLType.structFields wfields

                let fields' =
                    laidOut |> List.map (fun (n, t, offset, size) ->
                        let u = fields |> List.find (fun u -> Keywords.sanitize u.cUniformName = n)
                        { name = n; ctype = u.cUniformType; offset = offset; size = size })

                for (n, _, _, _) in laidOut do
                    let original = fields |> List.find (fun u -> Keywords.sanitize u.cUniformName = n)
                    uniformExpr <- Map.add original.cUniformName (varName + "." + n) uniformExpr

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
                let element, count =
                    match u.cUniformType with
                    | CType.CPointer(_, t) -> WGSLType.ofCType t, None
                    | CType.CArray(t, n) -> WGSLType.ofCType t, Some n
                    | t -> failwithf "[WGSL] '%s' is not a valid storage buffer type (%A)" u.cUniformName t

                let typeName =
                    match count with
                    | Some n -> sprintf "array<%s, %d>" (WGSLType.name element) n
                    | None -> sprintf "array<%s>" (WGSLType.name element)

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
                    typeName = typeName
                    access   = access
                })

        let mutable bindingExpr = Map.empty

        let textures : WGSLTextureBinding list =
            textureLikes |> List.choose (fun u ->
                match u.cUniformType with
                | CType.CIntrinsic { tag = (:? GLSLTextureLike as t) } ->
                    match t with
                    | GLSLTextureLike.GLSLTexture _ ->
                        let name = Keywords.sanitize u.cUniformName
                        bindingExpr <- Map.add u.cUniformName name bindingExpr
                        Some {
                            group    = config.group
                            binding  = nextBinding ()
                            name     = name
                            typeName = WGSLType.name (WGSLType.ofCType u.cUniformType)
                        }
                    | _ -> None
                | _ -> None)

        let samplers : WGSLSamplerBinding list =
            textureLikes |> List.choose (fun u ->
                match u.cUniformType with
                | CType.CIntrinsic { tag = (:? GLSLTextureLike as t) } ->
                    match t with
                    | GLSLTextureLike.GLSLSamplerState _ ->
                        let name = Keywords.sanitize u.cUniformName
                        bindingExpr <- Map.add u.cUniformName name bindingExpr
                        Some {
                            group    = config.group
                            binding  = nextBinding ()
                            name     = name
                            typeName = WGSLType.name (WGSLType.ofCType u.cUniformType)
                        }
                    | _ -> None
                | _ -> None)

        {
            uniformBuffers = uniformBuffers
            uniformExpr    = uniformExpr
            storageBuffers = storageBuffers
            storageExpr    = storageExpr
            textures       = textures
            samplers       = samplers
            bindingExpr    = bindingExpr
            compute        = compute
            workgroupVars  = workgroupVars
        }

// ---------------------------------------------------------------------------
// Expression / statement emission
// ---------------------------------------------------------------------------

type internal Scope =
    {
        config      : Config
        stage       : ShaderStage
        /// True when the module is a compute shader. Compute builtins are read
        /// from per-invocation `var<private>` globals that the compute entry
        /// point initializes, so helper functions may use them too.
        compute     : bool
        uniformExpr : Map<string, string>
        storageExpr : Map<string, string>
        /// texture/sampler uniform name -> WGSL binding variable
        bindingExpr : Map<string, string>
        /// semantic -> expression reading the entry point input
        inputExpr   : Map<string, string>
        /// semantic -> lvalue for the entry point output
        outputExpr  : Map<string, string>
        outputVar   : string option
        /// parameters declared as `ptr<function, T>` (FShade by-ref parameters)
        pointers    : Set<string>
    }

module internal Emit =

    let indent (s : string) =
        if s = "" then ""
        else
            s.Split('\n')
            |> Array.map (fun l -> if l.Length > 0 then "    " + l else l)
            |> String.concat "\n"

    let private normalizeSemantic (name : string) =
        if name = FShade.Intrinsics.FragmentPosition then FShade.Intrinsics.Position
        else name

    let private swizzle (c : list<CVecComponent>) =
        c |> List.map (fun c ->
            match c with
            | CVecComponent.X -> "x"
            | CVecComponent.Y -> "y"
            | CVecComponent.Z -> "z"
            | _ -> "w") |> String.concat ""

    let private formatFloat (v : float) =
        if Double.IsNaN v then "bitcast<f32>(0x7fc00000u)"
        elif Double.IsPositiveInfinity v then "bitcast<f32>(0x7f800000u)"
        elif Double.IsNegativeInfinity v then "bitcast<f32>(0xff800000u)"
        else
            let s = v.ToString("R", CultureInfo.InvariantCulture)
            if s.Contains "." || s.Contains "e" || s.Contains "E" then s
            else s + ".0"

    let private emitLiteral (t : CType) (l : CLiteral) =
        match l with
        | CLiteral.CBool v -> if v then "true" else "false"
        | CLiteral.Null -> "0"
        | CLiteral.CIntegral v ->
            match t with
            | CType.CInt(false, _) -> sprintf "%du" v
            | CType.CFloat _ -> formatFloat (float v)
            | _ -> string v
        | CLiteral.CFractional v -> formatFloat v
        | CLiteral.CString v -> sprintf "\"%s\"" v

    let private trySamplerArgs (e : CExpr) =
        match e with
        | CCallIntrinsic(_, ctor, [| t; s |])
            when not (isNull ctor.intrinsicName) && ctor.intrinsicName.Contains "sampler" ->
            Some (t, s)
        | _ -> None

    /// Translates the GLSL-flavoured compute builtins to the private globals
    /// that the compute entry point initializes from its WGSL parameters.
    let private tryComputeBuiltin (s : Scope) (tag : string) =
        let requireCompute name expr =
            if s.compute then Some expr
            else failwithf "[WGSL] %s is only available in compute shaders" name

        match tag with
        | "ivec3(gl_GlobalInvocationID)" -> requireCompute "getGlobalId()" "vec3<i32>(cs_global_id)"
        | "ivec3(gl_LocalInvocationID)" -> requireCompute "getLocalId()" "vec3<i32>(cs_local_id)"
        | "ivec3(gl_WorkGroupID)" -> requireCompute "getWorkGroupId()" "vec3<i32>(cs_workgroup_id)"
        | "ivec3(gl_NumWorkGroups)" -> requireCompute "getWorkGroupCount()" "vec3<i32>(cs_num_workgroups)"
        | "int(gl_LocalInvocationIndex)" -> requireCompute "getLocalIndex()" "i32(cs_local_index)"
        | "ivec3(gl_WorkGroupSize)" -> requireCompute "getWorkGroupSize()" "cs_workgroup_size"
        | _ -> None

    let rec emitExpr (s : Scope) (e : CExpr) : string =
        match e with
        | CVar v ->
            let name = Keywords.sanitize v.name
            if Set.contains v.name s.pointers then sprintf "(*%s)" name else name

        | CValue(t, lit) -> emitLiteral t lit

        | CCall(f, args) ->
            let args =
                if f.parameters.Length = args.Length then
                    Array.map2 (fun (p : CParameter) a ->
                        match p.modifier with
                        | CParameterModifier.In -> emitExpr s a
                        | _ ->
                            match a with
                            | CAddressOf _ -> emitExpr s a
                            | _ -> "&" + emitExpr s a) f.parameters args
                else
                    args |> Array.map (emitExpr s)
            sprintf "%s(%s)" (Keywords.sanitize f.name) (String.concat ", " args)

        | CReadInput(kind, _, name, index) ->
            match kind with
            | ParameterKind.Input ->
                let semantic = normalizeSemantic name
                match Map.tryFind semantic s.inputExpr with
                | Some e ->
                    let e =
                        match s.stage, semantic with
                        | ShaderStage.Vertex, (FShade.Intrinsics.VertexId | FShade.Intrinsics.InstanceId) ->
                            sprintf "i32(%s)" e
                        | _ -> e
                    match index with
                    | Some i -> sprintf "%s[%s]" e (emitExpr s i)
                    | None -> e
                | None -> failwithf "[WGSL] unknown input '%s'" name

            | ParameterKind.Output ->
                let semantic = normalizeSemantic name
                match Map.tryFind semantic s.outputExpr with
                | Some e ->
                    match index with
                    | Some i -> sprintf "%s[%s]" e (emitExpr s i)
                    | None -> e
                | None -> failwithf "[WGSL] unknown output '%s'" name

            | ParameterKind.Uniform ->
                let available () =
                    (s.uniformExpr |> Map.toList |> List.map fst)
                    @ (s.bindingExpr |> Map.toList |> List.map fst)
                    @ (s.storageExpr |> Map.toList |> List.map fst)
                    |> String.concat ", "
                let target =
                    match Map.tryFind name s.uniformExpr with
                    | Some e -> e
                    | None ->
                        match Map.tryFind name s.bindingExpr with
                        | Some e -> e
                        | None ->
                            match Map.tryFind name s.storageExpr with
                            | Some e -> e
                            | None -> failwithf "[WGSL] unknown uniform '%s' (available: %s)" name (available ())
                match index with
                | Some i -> sprintf "%s[%s]" target (emitExpr s i)
                | None -> target

            | k -> failwithf "[WGSL] unsupported parameter kind %A" k

        | CCallIntrinsic(_, f, args) -> emitIntrinsic s f args

        | CConditional(_, cond, i, e) ->
            sprintf "select(%s, %s, %s)" (emitExpr s e) (emitExpr s i) (emitExpr s cond)

        | CNeg(_, v) -> sprintf "(-%s)" (emitExpr s v)
        | CNot(_, v) -> sprintf "(!%s)" (emitExpr s v)

        | CAdd(_, l, r) -> sprintf "(%s + %s)" (emitExpr s l) (emitExpr s r)
        | CSub(_, l, r) -> sprintf "(%s - %s)" (emitExpr s l) (emitExpr s r)
        | CMul(_, l, r) -> sprintf "(%s * %s)" (emitExpr s l) (emitExpr s r)
        | CDiv(_, l, r) -> sprintf "(%s / %s)" (emitExpr s l) (emitExpr s r)

        | CMod(t, l, r) ->
            match t with
            | CType.CInt _ | CType.CVector(CType.CInt _, _) ->
                sprintf "(%s %% %s)" (emitExpr s l) (emitExpr s r)
            | _ ->
                // GLSL `mod` is floored, WGSL `%` truncates.
                let l = emitExpr s l
                let r = emitExpr s r
                sprintf "(%s - %s * floor(%s / %s))" l r l r

        | CMulMatMat(_, l, r) | CMulMatVec(_, l, r) | CMulVecMat(_, l, r) ->
            // Same convention as the GLSL backend with `reverseMatrixLogic`:
            // Aardvark matrices are row-major and are uploaded as-is, which
            // makes the operands swap.
            sprintf "(%s * %s)" (emitExpr s r) (emitExpr s l)

        | CMatrixElement(_, m, r, c) ->
            sprintf "%s[%s][%s]" (emitExpr s m) (emitExpr s r) (emitExpr s c)

        | CConvertMatrix(t, _) ->
            failwithf "[WGSL] matrix-to-matrix conversion is not implemented (%A)" t

        | CTranspose(_, m) -> sprintf "transpose(%s)" (emitExpr s m)

        | CDot(_, l, r) -> sprintf "dot(%s, %s)" (emitExpr s l) (emitExpr s r)
        | CCross(_, l, r) -> sprintf "cross(%s, %s)" (emitExpr s l) (emitExpr s r)

        | CVecSwizzle(_, v, comps) -> sprintf "%s.%s" (emitExpr s v) (swizzle comps)
        | CVecItem(_, v, i) -> sprintf "%s[%s]" (emitExpr s v) (emitExpr s i)

        | CNewVector(t, components) ->
            let ty = WGSLType.name (WGSLType.ofCType t)
            sprintf "%s(%s)" ty (components |> List.map (emitExpr s) |> String.concat ", ")

        | CNewMatrix(t, elements) ->
            let ty = WGSLType.name (WGSLType.ofCType t)
            sprintf "%s(%s)" ty (elements |> List.map (emitExpr s) |> String.concat ", ")

        | CMatrixFromRows(t, rows) ->
            let ty = WGSLType.name (WGSLType.ofCType t)
            sprintf "%s(%s)" ty (rows |> List.map (emitExpr s) |> String.concat ", ")

        | CMatrixFromCols(t, cols) ->
            let ty = WGSLType.name (WGSLType.ofCType t)
            sprintf "transpose(%s(%s))" ty (cols |> List.map (emitExpr s) |> String.concat ", ")

        | CMatrixRow(_, m, row) ->
            sprintf "%s[%s]" (emitExpr s m) (emitExpr s row)

        | CMatrixCol(t, m, col) ->
            match t with
            | CType.CVector(_, d) ->
                let m = emitExpr s m
                let col = emitExpr s col
                let args = List.init d (fun i -> sprintf "%s[%d][%s]" m i col)
                sprintf "vec%d<f32>(%s)" d (String.concat ", " args)
            | _ -> failwithf "[WGSL] invalid matrix column type %A" t

        | CVecLength(_, v) -> sprintf "length(%s)" (emitExpr s v)

        | CConvert(t, v) ->
            let ty = WGSLType.ofCType t
            match ty with
            | WGSLType.Scalar _ | WGSLType.Vector _ ->
                sprintf "%s(%s)" (WGSLType.name ty) (emitExpr s v)
            | _ -> failwithf "[WGSL] unsupported conversion to %A" ty

        | CAnd(l, r) -> sprintf "(%s && %s)" (emitExpr s l) (emitExpr s r)
        | COr(l, r) -> sprintf "(%s || %s)" (emitExpr s l) (emitExpr s r)

        | CBitAnd(_, l, r) -> sprintf "(%s & %s)" (emitExpr s l) (emitExpr s r)
        | CBitOr(_, l, r) -> sprintf "(%s | %s)" (emitExpr s l) (emitExpr s r)
        | CBitXor(_, l, r) -> sprintf "(%s ^ %s)" (emitExpr s l) (emitExpr s r)
        | CBitNot(_, v) -> sprintf "(~%s)" (emitExpr s v)
        | CLeftShift(_, l, r) -> sprintf "(%s << %s)" (emitExpr s l) (emitExpr s r)
        | CRightShift(_, l, r) -> sprintf "(%s >> %s)" (emitExpr s l) (emitExpr s r)

        | CVecAnyEqual(l, r) -> sprintf "any(%s == %s)" (emitExpr s l) (emitExpr s r)
        | CVecAllNotEqual(l, r) -> sprintf "all(%s != %s)" (emitExpr s l) (emitExpr s r)
        | CVecAnyLess(l, r) -> sprintf "any(%s < %s)" (emitExpr s l) (emitExpr s r)
        | CVecAllLess(l, r) -> sprintf "all(%s < %s)" (emitExpr s l) (emitExpr s r)
        | CVecAnyLequal(l, r) -> sprintf "any(%s <= %s)" (emitExpr s l) (emitExpr s r)
        | CVecAllLequal(l, r) -> sprintf "all(%s <= %s)" (emitExpr s l) (emitExpr s r)
        | CVecAnyGreater(l, r) -> sprintf "any(%s > %s)" (emitExpr s l) (emitExpr s r)
        | CVecAllGreater(l, r) -> sprintf "all(%s > %s)" (emitExpr s l) (emitExpr s r)
        | CVecAnyGequal(l, r) -> sprintf "any(%s >= %s)" (emitExpr s l) (emitExpr s r)
        | CVecAllGequal(l, r) -> sprintf "all(%s >= %s)" (emitExpr s l) (emitExpr s r)

        | CLess(l, r) -> sprintf "(%s < %s)" (emitExpr s l) (emitExpr s r)
        | CLequal(l, r) -> sprintf "(%s <= %s)" (emitExpr s l) (emitExpr s r)
        | CGreater(l, r) -> sprintf "(%s > %s)" (emitExpr s l) (emitExpr s r)
        | CGequal(l, r) -> sprintf "(%s >= %s)" (emitExpr s l) (emitExpr s r)
        | CEqual(l, r) -> sprintf "(%s == %s)" (emitExpr s l) (emitExpr s r)
        | CNotEqual(l, r) -> sprintf "(%s != %s)" (emitExpr s l) (emitExpr s r)

        | CAddressOf(_, target) -> "&" + emitExpr s target

        | CField(_, target, name) -> sprintf "%s.%s" (emitExpr s target) (Keywords.sanitize name)
        | CItem(_, target, index) -> sprintf "%s[%s]" (emitExpr s target) (emitExpr s index)

        | CNewStruct(t, args) ->
            let ty = WGSLType.name (WGSLType.ofCType t)
            sprintf "%s(%s)" ty (args |> List.map (emitExpr s) |> String.concat ", ")

        | CDebugPrintf _ ->
            failwith "[WGSL] Debug.Printf is not supported by the WGSL backend"

    and emitIntrinsic (s : Scope) (f : CIntrinsic) (args : CExpr[]) : string =
        if f.isSamplerFunction then
            match f.tag with
            | :? string as fmt ->
                match trySamplerArgs args.[0] with
                | None -> failwithf "[WGSL] sampler call was not split (expected a combined sampler): %s" fmt
                | Some (tex, sam) ->
                    let tex = emitExpr s tex
                    let sam = emitExpr s sam
                    let rest = args.[1..] |> Array.map (emitExpr s)
                    let join = String.concat ", "
                    match fmt with
                    | "texture({0}, {1})" -> sprintf "textureSample(%s, %s, %s)" tex sam (join rest)
                    | "textureLod({0}, {1}, {2})" -> sprintf "textureSampleLevel(%s, %s, %s)" tex sam (join rest)
                    | "textureGrad({0}, {1}, {2}, {3})" -> sprintf "textureSampleGrad(%s, %s, %s)" tex sam (join rest)
                    | "textureSize({0}, 0)" -> sprintf "textureDimensions(%s)" tex
                    | "textureSize({0}, {1})" -> sprintf "textureDimensions(%s, %s)" tex (join rest)
                    | "textureSamples({0})" -> sprintf "textureNumSamples(%s)" tex
                    | "textureQueryLevels({0})" -> sprintf "textureNumLevels(%s)" tex
                    | "texelFetch({0}, {1})" -> sprintf "textureLoad(%s, %s, 0)" tex (join rest)
                    | "texelFetch({0}, {1}, {2})" -> sprintf "textureLoad(%s, %s)" tex (join rest)
                    | _ -> failwithf "[WGSL] unsupported sampler intrinsic '%s'" fmt
            | _ -> failwithf "[WGSL] invalid sampler intrinsic %A" f

        else
            let emitted = args |> Array.map (emitExpr s)
            match f.tag with
            | :? string as tag ->
                match tryComputeBuiltin s tag with
                | Some e -> e
                | None ->
                    if tag = "discard" then
                        failwith "[WGSL] discard cannot be used in expression position"
                    elif tag = "barrier()" then
                        "workgroupBarrier()"
                    elif tag.Contains "{" then
                        WGSLIntrinsics.validateTemplate tag |> ignore
                        Regex.Replace(
                            tag,
                            @"\{(\d+)\}",
                            MatchEvaluator(fun m ->
                                let i = int m.Groups.[1].Value
                                if i < emitted.Length then emitted.[i] else m.Value)
                        )
                    else tag
            | null ->
                let name = WGSLIntrinsics.resolve emitted.Length f.intrinsicName
                sprintf "%s(%s)" name (String.concat ", " emitted)
            | _ -> failwithf "[WGSL] unsupported intrinsic %A" f

    and emitRExpr (s : Scope) (r : CRExpr) : string =
        match r with
        | CRExpr e -> emitExpr s e
        | CRArray(t, values) ->
            match t with
            | CType.CArray(et, n) ->
                sprintf "array<%s, %d>(%s)"
                    (WGSLType.name (WGSLType.ofCType et)) n
                    (values |> List.map (emitExpr s) |> String.concat ", ")
            | _ -> failwithf "[WGSL] invalid array initializer type %A" t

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

    and emitStatement (s : Scope) (st : CStatement) : string =
        match st with
        | CNop -> ""

        | CDo e ->
            match e with
            | CCallIntrinsic(_, f, _) when (match f.tag with :? string as t -> t = "discard" | _ -> false) ->
                "discard;"
            | _ -> emitExpr s e + ";"

        | CDeclare(v, rhs) ->
            let ty = WGSLType.name (WGSLType.ofCType v.ctype)
            let name = Keywords.sanitize v.name
            match rhs with
            | Some r -> sprintf "var %s: %s = %s;" name ty (emitRExpr s r)
            | None -> sprintf "var %s: %s;" name ty

        | CWrite(lhs, value) ->
            sprintf "%s = %s;" (emitLExpr s lhs) (emitExpr s value)

        | CIncrement(pre, v) ->
            let v = emitLExpr s v
            if pre then sprintf "++%s;" v else sprintf "%s++;" v

        | CDecrement(pre, v) ->
            let v = emitLExpr s v
            if pre then sprintf "--%s;" v else sprintf "%s--;" v

        | CSequential statements ->
            statements |> List.map (emitStatement s) |> List.filter (fun s -> s <> "") |> String.concat "\n"

        | CIsolated statements ->
            let inner = statements |> List.map (emitStatement s) |> List.filter (fun s -> s <> "") |> String.concat "\n"
            sprintf "{\n%s\n}" (indent inner)

        | CReturn ->
            match s.outputVar with
            | Some o -> sprintf "return %s;" o
            | None -> "return;"

        | CReturnValue v -> sprintf "return %s;" (emitExpr s v)

        | CWriteOutput(name, index, value) ->
            let semantic = normalizeSemantic name
            match Map.tryFind semantic s.outputExpr with
            | Some target ->
                match index, value with
                | None, CRExpr e -> sprintf "%s = %s;" target (emitExpr s e)
                | None, CRArray(_, values) ->
                    values |> List.mapi (fun i v -> sprintf "%s[%d] = %s;" target i (emitExpr s v)) |> String.concat "\n"
                | Some _, _ -> failwith "[WGSL] indexed outputs (arrays of varyings) are not supported"
            | None -> failwithf "[WGSL] unknown output semantic '%s'" name

        | CBreak -> "break;"
        | CContinue -> "continue;"

        | CFor(init, cond, step, body) ->
            let body = emitStatement s body
            match init with
            | CSequential _ | CIsolated _ | CNop ->
                let init = emitStatement s init
                let step = (emitStatement s step).TrimEnd(';')
                [ init; sprintf "for (; %s; %s) {\n%s\n}" (emitExpr s cond) step (indent body) ]
                |> List.filter (fun s -> s <> "")
                |> String.concat "\n"
            | _ ->
                let init = (emitStatement s init).TrimEnd(';')
                let step = (emitStatement s step).TrimEnd(';')
                sprintf "for (%s; %s; %s) {\n%s\n}" init (emitExpr s cond) step (indent body)

        | CWhile(guard, body) ->
            sprintf "while (%s) {\n%s\n}" (emitExpr s guard) (indent (emitStatement s body))

        | CDoWhile(guard, body) ->
            let body = emitStatement s body
            sprintf "loop {\n%s\n    if (!(%s)) { break; }\n}" (indent body) (emitExpr s guard)

        | CIfThenElse(cond, i, CNop) ->
            sprintf "if (%s) {\n%s\n}" (emitExpr s cond) (indent (emitStatement s i))

        | CIfThenElse(cond, CNop, e) ->
            sprintf "if (!(%s)) {\n%s\n}" (emitExpr s cond) (indent (emitStatement s e))

        | CIfThenElse(cond, i, e) ->
            sprintf "if (%s) {\n%s\n} else {\n%s\n}"
                (emitExpr s cond) (indent (emitStatement s i)) (indent (emitStatement s e))

        | CSwitch(value, cases) ->
            let cases =
                cases
                |> Array.sortBy (fun (lit, _) -> match lit with CLiteral.Null -> 1 | _ -> 0)
                |> Array.map (fun (lit, body) ->
                    let label =
                        match lit with
                        | CLiteral.Null -> "default"
                        | CLiteral.CIntegral v -> sprintf "case %d" v
                        | _ -> failwithf "[WGSL] unsupported switch case %A" lit
                    sprintf "%s: {\n%s\n}" label (indent (emitStatement s body)))
            sprintf "switch (%s) {\n%s\n}" (emitExpr s value) (String.concat "\n" cases)

// ---------------------------------------------------------------------------
// Entry points and module assembly
// ---------------------------------------------------------------------------

module internal Assemble =

    let private builtinAttribute (stage : ShaderStage) (kind : ParameterKind) (semantic : string) =
        match kind, stage, semantic with
        | ParameterKind.Input, ShaderStage.Vertex, "VertexId" -> Some "@builtin(vertex_index)"
        | ParameterKind.Input, ShaderStage.Vertex, "InstanceId" -> Some "@builtin(instance_index)"
        | ParameterKind.Input, ShaderStage.Fragment, "FragCoord" -> Some "@builtin(position)"
        | ParameterKind.Input, ShaderStage.Fragment, "FrontFacing" -> Some "@builtin(front_facing)"
        | ParameterKind.Input, ShaderStage.Fragment, "SampleId" -> Some "@builtin(sample_index)"
        | ParameterKind.Input, ShaderStage.Fragment, "SampleMask" -> Some "@builtin(sample_mask)"
        | ParameterKind.Output, ShaderStage.Vertex, "Positions" -> Some "@builtin(position)"
        | ParameterKind.Output, ShaderStage.Fragment, "Depth" -> Some "@builtin(frag_depth)"
        | ParameterKind.Output, ShaderStage.Fragment, "SampleMask" -> Some "@builtin(sample_mask)"
        | _ -> None

    let private builtinType (attr : string) =
        match attr with
        | "@builtin(vertex_index)" | "@builtin(instance_index)" -> "u32"
        | "@builtin(position)" -> "vec4<f32>"
        | "@builtin(front_facing)" -> "bool"
        | "@builtin(sample_index)" -> "u32"
        | "@builtin(sample_mask)" -> "u32"
        | "@builtin(frag_depth)" -> "f32"
        | a -> failwithf "[WGSL] unknown builtin %s" a

    let private normalizeSemantic (name : string) =
        if name = FShade.Intrinsics.FragmentPosition then FShade.Intrinsics.Position
        else name

    let private memberText (attr : WGSLAttribute) (builtin : string option) =
        match builtin with
        | Some b -> sprintf "%s %s: %s," b attr.name attr.typeName
        | None -> sprintf "@location(%d) %s: %s," attr.location attr.name attr.typeName

    let private alwaysReturns (st : CStatement) =
        let rec go st =
            match st with
            | CReturn | CReturnValue _ -> true
            | CSequential xs | CIsolated xs -> xs |> List.exists go
            | CIfThenElse(_, i, e) -> go i && go e
            | _ -> false
        go st

    let private emitEntry (config : Config) (layout : Layout) (e : CEntryDef) =
        let stages =
            e.cDecorations
            |> List.tryPick (function EntryDecoration.Stages s -> Some s | _ -> None)
            |> Option.defaultValue (ShaderStageDescription.Graphics { prev = None; self = ShaderStage.Vertex; next = None })

        let stage = stages.Stage
        let isCompute = stage = ShaderStage.Compute

        // WebGPU only has vertex, fragment and compute stages. Geometry and
        // tessellation do not exist in the API, and the raytracing proposals
        // are not shipped. Fail with an actionable message instead of
        // emitting invalid WGSL.
        match stage with
        | ShaderStage.Vertex | ShaderStage.Fragment | ShaderStage.Compute -> ()
        | ShaderStage.Geometry ->
            failwith "[WGSL] WebGPU has no geometry shader stage. Generate the extra geometry in a compute shader (write the vertices to a storage buffer) and draw it with drawIndirect."
        | ShaderStage.TessControl | ShaderStage.TessEval ->
            failwith "[WGSL] WebGPU has no tessellation shader stages. Tessellate in a compute shader (or on the CPU) and draw the resulting vertices."
        | ShaderStage.RayGeneration
        | ShaderStage.Intersection
        | ShaderStage.AnyHit
        | ShaderStage.ClosestHit
        | ShaderStage.Miss
        | ShaderStage.Callable ->
            failwith "[WGSL] WebGPU has no raytracing pipeline: the acceleration-structure and ray-query proposals are not shipped. Use a compute shader with explicit BVH traversal, or compile this effect with the GLSL backend."
        | s ->
            failwithf "[WGSL] unsupported stage %A" s

        if not isCompute && not e.cArguments.IsEmpty then
            failwith "[WGSL] entry point arguments are only implemented for compute stages"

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

        let mutable location = 0
        let inputs =
            e.cInputs |> List.map (fun p ->
                let semantic = normalizeSemantic p.cParamSemantic
                let field = Keywords.sanitize p.cParamName
                match builtinAttribute stage ParameterKind.Input semantic with
                | Some attr ->
                    let ty = builtinType attr
                    { name = field; semantic = semantic; location = -1; typeName = ty; ctype = p.cParamType }, (semantic, field, Some attr)
                | None ->
                    let ty = WGSLType.name (WGSLType.ofCType p.cParamType)
                    let loc = location
                    location <- location + 1
                    { name = field; semantic = semantic; location = loc; typeName = ty; ctype = p.cParamType }, (semantic, field, None))

        let mutable outLocation = 0
        let outputs =
            e.cOutputs |> List.map (fun p ->
                let semantic = normalizeSemantic p.cParamSemantic
                let field = Keywords.sanitize p.cParamName
                match builtinAttribute stage ParameterKind.Output semantic with
                | Some attr ->
                    let ty = builtinType attr
                    { name = field; semantic = semantic; location = -1; typeName = ty; ctype = p.cParamType }, (semantic, field, Some attr)
                | None ->
                    let ty = WGSLType.name (WGSLType.ofCType p.cParamType)
                    let loc =
                        p.cParamDecorations
                        |> Seq.tryPick (function ParameterDecoration.Slot s -> Some s | _ -> None)
                        |> Option.defaultValue outLocation
                    outLocation <- max (loc + 1) outLocation
                    { name = field; semantic = semantic; location = loc; typeName = ty; ctype = p.cParamType }, (semantic, field, None))

        let scope =
            {
                config       = config
                stage        = stage
                compute      = isCompute
                uniformExpr  = layout.uniformExpr
                storageExpr  = layout.storageExpr
                bindingExpr  = layout.bindingExpr
                inputExpr    = inputs |> List.map (fun (_, (sem, field, _)) -> sem, "input." + field) |> Map.ofList
                outputExpr   = outputs |> List.map (fun (_, (sem, field, _)) -> sem, "output." + field) |> Map.ofList
                outputVar    = if outputs.IsEmpty then None else Some "output"
                pointers     = Set.empty
            }

        let body = Emit.emitStatement scope e.cBody

        let inStructName = entryName + "_input"
        let outStructName = entryName + "_output"

        let mutable text = StringBuilder()

        if not inputs.IsEmpty then
            text.AppendLine(sprintf "struct %s {" inStructName) |> ignore
            for (attr, (_, _, b)) in inputs do
                text.AppendLine("    " + memberText attr b) |> ignore
            text.AppendLine "};" |> ignore
            text.AppendLine() |> ignore

        if not outputs.IsEmpty then
            text.AppendLine(sprintf "struct %s {" outStructName) |> ignore
            for (attr, (_, _, b)) in outputs do
                text.AppendLine("    " + memberText attr b) |> ignore
            text.AppendLine "};" |> ignore
            text.AppendLine() |> ignore

        // WGSL exposes the compute builtins as entry-point parameters. The
        // module-level `var<private>` globals let helper functions read them.
        let computeParams =
            if isCompute then
                [
                    "cs_global_id_in", "cs_global_id", "@builtin(global_invocation_id)", "vec3<u32>"
                    "cs_local_id_in", "cs_local_id", "@builtin(local_invocation_id)", "vec3<u32>"
                    "cs_local_index_in", "cs_local_index", "@builtin(local_invocation_index)", "u32"
                    "cs_workgroup_id_in", "cs_workgroup_id", "@builtin(workgroup_id)", "vec3<u32>"
                    "cs_num_workgroups_in", "cs_num_workgroups", "@builtin(num_workgroups)", "vec3<u32>"
                ]
            else []

        let bodyText =
            if isCompute then
                let prologue =
                    computeParams
                    |> List.map (fun (p, g, _, _) -> sprintf "%s = %s;" g p)
                    |> String.concat "\n"
                prologue + "\n" + body
            else
                match scope.outputVar with
                | Some o ->
                    let decl = sprintf "var %s: %s;" o outStructName
                    if alwaysReturns e.cBody then decl + "\n" + body
                    else decl + "\n" + body + "\n" + sprintf "return %s;" o
                | None -> body

        let param =
            if isCompute then
                computeParams
                |> List.map (fun (p, _, a, t) -> sprintf "%s %s: %s" a p t)
                |> String.concat ", "
                |> sprintf "(%s)"
            elif inputs.IsEmpty then "()"
            else sprintf "(input: %s)" inStructName

        let ret =
            if isCompute || outputs.IsEmpty then ""
            else sprintf " -> %s" outStructName

        let attrs =
            match stage with
            | ShaderStage.Vertex -> [ "@vertex" ]
            | ShaderStage.Fragment -> [ "@fragment" ]
            | ShaderStage.Compute ->
                [
                    "@compute"
                    sprintf "@workgroup_size(%d, %d, %d)" localSize.X localSize.Y localSize.Z
                ]
            | s -> failwithf "[WGSL] no entry attribute for stage %A" s

        for attr in attrs do
            text.AppendLine attr |> ignore
        text.AppendLine(sprintf "fn %s%s%s {" entryName param ret) |> ignore
        text.AppendLine(Emit.indent bodyText) |> ignore
        text.AppendLine "}" |> ignore

        let info =
            {
                stage   = stage
                entry   = entryName
                inputs  = inputs |> List.map fst
                outputs = outputs |> List.map fst
            }

        text.ToString(), info

    let private emitStructDef (name : string, fields : list<CType * string>) =
        let wfields = fields |> List.map (fun (t, n) -> Keywords.sanitize n, WGSLType.ofCType t)
        let laidOut = WGSLType.structFields wfields
        let sb = StringBuilder()
        sb.AppendLine(sprintf "struct %s {" (Keywords.sanitize name)) |> ignore
        for (n, t, _, _) in laidOut do
            sb.AppendLine(sprintf "    %s: %s," n (WGSLType.name t)) |> ignore
        sb.AppendLine "};" |> ignore
        sb.ToString()

    let private emitUniformBuffer (b : WGSLUniformBuffer) =
        let sb = StringBuilder()
        sb.AppendLine(sprintf "struct %s {" b.name) |> ignore
        for f in b.fields do
            sb.AppendLine(sprintf "    %s: %s," f.name (WGSLType.name (WGSLType.ofCType f.ctype))) |> ignore
        sb.AppendLine "};" |> ignore
        sb.AppendLine(sprintf "@group(%d) @binding(%d) var<uniform> %s: %s;" b.group b.binding b.varName b.name) |> ignore
        sb.ToString()

    let private emitFunction (layout : Layout) (config : Config) (signature : CFunctionSignature) (body : CStatement) =
        let pointers =
            signature.parameters
            |> Array.choose (fun p ->
                match p.modifier with
                | CParameterModifier.In -> None
                | _ -> Some p.name)
            |> Set.ofArray

        let parameters =
            signature.parameters |> Array.map (fun p ->
                let name = Keywords.sanitize p.name
                let ty = WGSLType.name (WGSLType.ofCType p.ctype)
                match p.modifier with
                | CParameterModifier.In -> sprintf "%s: %s" name ty
                | _ -> sprintf "%s: ptr<function, %s>" name ty)

        let scope =
            {
                config      = config
                stage       = ShaderStage.Vertex
                compute     = layout.compute
                uniformExpr = layout.uniformExpr
                storageExpr = layout.storageExpr
                bindingExpr = layout.bindingExpr
                inputExpr   = Map.empty
                outputExpr  = Map.empty
                outputVar   = None
                pointers    = pointers
            }

        let body = Emit.emitStatement scope body
        let ret = WGSLType.ofCType signature.returnType
        let retText =
            if ret = WGSLType.Void then "" else sprintf " -> %s" (WGSLType.name ret)

        let sb = StringBuilder()
        sb.AppendLine(sprintf "fn %s(%s)%s {" (Keywords.sanitize signature.name) (String.concat ", " parameters) retText) |> ignore
        sb.AppendLine(Emit.indent body) |> ignore
        sb.AppendLine "}" |> ignore
        sb.ToString()

    let private emitConstant (t : CType) (name : string) (init : CRExpr) (layout : Layout) (config : Config) =
        let scope =
            {
                config      = config
                stage       = ShaderStage.Vertex
                compute     = layout.compute
                uniformExpr = layout.uniformExpr
                storageExpr = layout.storageExpr
                bindingExpr = layout.bindingExpr
                inputExpr   = Map.empty
                outputExpr  = Map.empty
                outputVar   = None
                pointers    = Set.empty
            }
        sprintf "const %s = %s;" (Keywords.sanitize name) (Emit.emitRExpr scope init)

    let assemble (config : Config) (m : CModule) : WGSLShader =
        let rec flatten (d : CValueDef) =
            match d with
            | CConditionalDef(_, inner) -> inner |> List.collect flatten
            | d -> [d]

        let values = m.values |> List.collect flatten

        let isComputeEntry (e : CEntryDef) =
            e.cDecorations
            |> List.exists (function EntryDecoration.Stages s -> s.Stage = ShaderStage.Compute | _ -> false)

        let computeEntries =
            values |> List.choose (function CEntryDef e when isComputeEntry e -> Some e | _ -> None)

        let compute = not computeEntries.IsEmpty
        let layout = Layout.build config compute m.uniforms

        let sb = StringBuilder()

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
            // The compute entry point receives the WGSL builtins as parameters
            // and copies them into these per-invocation globals so that helper
            // functions can read them as well.
            for (name, ty) in
                [
                    "cs_global_id", "vec3<u32>"
                    "cs_local_id", "vec3<u32>"
                    "cs_local_index", "u32"
                    "cs_workgroup_id", "vec3<u32>"
                    "cs_num_workgroups", "vec3<u32>"
                ] do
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
                | _ -> failwithf "[WGSL] compute entry points with different workgroup sizes (%A) cannot share one module" sizes

            sb.AppendLine(sprintf "const cs_workgroup_size = vec3<i32>(%d, %d, %d);" localSize.X localSize.Y localSize.Z) |> ignore

        if layout.textures.Length + layout.samplers.Length + layout.uniformBuffers.Length + layout.storageBuffers.Length + layout.workgroupVars.Length > 0 || compute then
            sb.AppendLine() |> ignore

        let mutable stages = []

        for v in values do
            match v with
            | CConstant(t, name, init) ->
                sb.AppendLine(emitConstant t name init layout config) |> ignore

            | CFunctionDef(signature, body) ->
                sb.AppendLine(emitFunction layout config signature body) |> ignore

            | CEntryDef e ->
                let text, info = emitEntry config layout e
                sb.AppendLine(text) |> ignore
                stages <- info :: stages

            | CConditionalDef _ ->
                failwith "[WGSL] internal error: conditional definition was not flattened"

            | CUniformDef _ ->
                ()

            | CRaytracingDataDef r ->
                if not r.IsEmpty then
                    failwith "[WGSL] raytracing data is not supported by the WebGPU backend: WebGPU has no raytracing pipeline. Use a compute shader with explicit BVH traversal, or compile the effect with the GLSL backend."

        let iface =
            {
                stages         = List.rev stages
                uniformBuffers = layout.uniformBuffers
                storageBuffers = layout.storageBuffers
                textures       = layout.textures
                samplers       = layout.samplers
            }

        { code = sb.ToString(); iface = iface }
