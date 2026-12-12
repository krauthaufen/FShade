namespace FShade.WGSL

open System

open FShade
open FShade.Imperative
open FShade.GLSL

/// The scalar component types WGSL can express on the wire.
[<RequireQualifiedAccess>]
type WGSLScalar =
    | F32
    | I32
    | U32
    | Bool

/// A WGSL type together with the information needed to compute host-side
/// buffer layouts. `Struct` carries its fields so that sizes/offsets can be
/// computed without looking anything up.
type WGSLType =
    | Scalar of WGSLScalar
    | Vector of dim : int * elem : WGSLScalar
    | Matrix of cols : int * rows : int
    | Array of element : WGSLType * length : int option
    | Struct of name : string * fields : (string * WGSLType) list
    | Texture of GLSLTextureType
    | Sampler of isComparison : bool
    | Void

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module WGSLType =

    let scalarName (s : WGSLScalar) =
        match s with
        | WGSLScalar.F32 -> "f32"
        | WGSLScalar.I32 -> "i32"
        | WGSLScalar.U32 -> "u32"
        | WGSLScalar.Bool -> "bool"

    let private textureName (t : GLSLTextureType) =
        let valueType =
            match t.valueType with
            | GLSLType.Int(true, _)  -> "i32"
            | GLSLType.Int(false, _) -> "u32"
            | _                      -> "f32"

        if t.isShadow then
            match t.dimension, t.isArray, t.isMS with
            | SamplerDimension.Sampler2d, false, false -> "texture_depth_2d"
            | SamplerDimension.Sampler2d, true,  false -> "texture_depth_2d_array"
            | SamplerDimension.SamplerCube, false, false -> "texture_depth_cube"
            | SamplerDimension.SamplerCube, true, false -> "texture_depth_cube_array"
            | SamplerDimension.Sampler2d, _, true -> "texture_depth_multisampled_2d"
            | d, a, m -> failwithf "[WGSL] unsupported shadow sampler (%A, array = %b, ms = %b)" d a m
        else
            match t.dimension, t.isArray, t.isMS with
            | SamplerDimension.Sampler1d, false, false -> sprintf "texture_1d<%s>" valueType
            | SamplerDimension.Sampler2d, false, false -> sprintf "texture_2d<%s>" valueType
            | SamplerDimension.Sampler2d, true,  false -> sprintf "texture_2d_array<%s>" valueType
            | SamplerDimension.Sampler2d, false, true  -> sprintf "texture_multisampled_2d<%s>" valueType
            | SamplerDimension.Sampler3d, false, false -> sprintf "texture_3d<%s>" valueType
            | SamplerDimension.SamplerCube, false, false -> sprintf "texture_cube<%s>" valueType
            | SamplerDimension.SamplerCube, true, false -> sprintf "texture_cube_array<%s>" valueType
            | d, a, m -> failwithf "[WGSL] unsupported sampler (%A, array = %b, ms = %b)" d a m

    /// The WGSL spelling of a type.
    let rec name (t : WGSLType) =
        match t with
        | Scalar s -> scalarName s
        | Vector(d, s) -> sprintf "vec%d<%s>" d (scalarName s)
        | Matrix(c, r) -> sprintf "mat%dx%d<f32>" c r
        | Array(e, Some n) -> sprintf "array<%s, %d>" (name e) n
        | Array(e, None) -> sprintf "array<%s>" (name e)
        | Struct(n, _) -> Keywords.sanitize n
        | Texture t -> textureName t
        | Sampler true -> "sampler_comparison"
        | Sampler false -> "sampler"
        | Void -> "void"

    let private roundUp (alignment : int) (value : int) =
        if alignment <= 1 then value
        else ((value + alignment - 1) / alignment) * alignment

    /// (size, alignment) following the WGSL address-space layout rules.
    /// Arrays are laid out with a stride of roundUp(align, size), which is what
    /// WGSL does for both uniform and storage address spaces.
    let rec sizeAlign (t : WGSLType) : int * int =
        match t with
        | Scalar (WGSLScalar.F32 | WGSLScalar.I32 | WGSLScalar.U32) -> 4, 4
        | Scalar WGSLScalar.Bool -> failwith "[WGSL] bool is not host-shareable"
        | Vector(d, _) ->
            match d with
            | 2 -> 8, 8
            | 3 -> 12, 16
            | 4 -> 16, 16
            | _ -> failwithf "[WGSL] invalid vector dimension %d" d
        | Matrix(c, r) ->
            let s, a = sizeAlign (Vector(r, WGSLScalar.F32))
            let stride = roundUp a s
            stride * c, a
        | Array(e, Some n) ->
            let s, a = sizeAlign e
            let stride = roundUp a s
            stride * n, a
        | Array(_, None) ->
            failwith "[WGSL] runtime-sized array has no static size"
        | Struct(_, fields) ->
            let mutable offset = 0
            let mutable alignment = 1
            for (_, ft) in fields do
                let s, a = sizeAlign ft
                alignment <- max alignment a
                offset <- roundUp a offset + s
            roundUp alignment offset, alignment
        | Texture _ | Sampler _ -> failwith "[WGSL] opaque types are not host-shareable"
        | Void -> 0, 1

    let size (t : WGSLType) = fst (sizeAlign t)
    let align (t : WGSLType) = snd (sizeAlign t)

    /// Offsets of the struct fields, following WGSL rules.
    let structFields (fields : (string * WGSLType) list) =
        let mutable cursor = 0
        fields |> List.map (fun (n, ft) ->
            let s, a = sizeAlign ft
            let offset = roundUp a cursor
            let field = (n, ft, offset, s)
            cursor <- offset + s
            field
        )

    let rec private scalarOfCType (t : CType) =
        match t with
        | CType.CFloat 32 -> WGSLScalar.F32
        | CType.CInt(true, 32) -> WGSLScalar.I32
        | CType.CInt(false, 32) -> WGSLScalar.U32
        | CType.CBool -> WGSLScalar.Bool
        | _ -> failwithf "[WGSL] unsupported scalar type %A (only f32/i32/u32/bool are available)" t

    let rec ofCType (t : CType) : WGSLType =
        match t with
        | CType.CBool -> Scalar WGSLScalar.Bool
        | CType.CVoid -> Void
        | CType.CInt(signed, 32) -> Scalar (if signed then WGSLScalar.I32 else WGSLScalar.U32)
        | CType.CInt _ -> failwithf "[WGSL] unsupported integer width in %A (WGSL has 32-bit integers only)" t
        | CType.CFloat 32 -> Scalar WGSLScalar.F32
        | CType.CFloat _ -> failwithf "[WGSL] unsupported float width in %A (WebGPU exposes f32 only)" t
        | CType.CColor(et, d) | CType.CVector(et, d) -> Vector(d, scalarOfCType et)
        | CType.CMatrix(et, rows, cols) ->
            match et with
            | CType.CFloat 32 -> Matrix(cols, rows)
            | _ -> failwithf "[WGSL] unsupported matrix element type %A" et
        | CType.CArray(et, n) -> Array(ofCType et, Some n)
        | CType.CPointer(_, et) -> Array(ofCType et, None)
        | CType.CStruct(n, fields) ->
            Struct(n, fields |> List.map (fun (ft, fn) -> fn, ofCType ft))
        | CType.CIntrinsic i ->
            match i.tag with
            | :? GLSLTextureLike as t ->
                match t with
                | GLSLTextureLike.GLSLSampler s ->
                    Texture {
                        dimension = s.dimension
                        isShadow  = s.isShadow
                        isArray   = s.isArray
                        isMS      = s.isMS
                        valueType = s.valueType
                    }
                | GLSLTextureLike.GLSLTexture t -> Texture t
                | GLSLTextureLike.GLSLSamplerState shadow -> Sampler shadow
                | GLSLTextureLike.GLSLImage img ->
                    failwithf "[WGSL] storage images are not implemented yet (%A)" img
            | _ ->
                failwithf "[WGSL] unsupported intrinsic type %A" i

    /// WGSL requires array elements in the uniform address space to have a
    /// stride that is a multiple of 16 bytes. Report the first violation with
    /// enough context to fix it.
    let rec validateUniform (path : string) (t : WGSLType) =
        match t with
        | Array(e, Some _) ->
            let s, a = sizeAlign e
            let stride = roundUp a s
            if stride % 16 <> 0 then
                failwithf "[WGSL] uniform member '%s' is an array with element stride %d; WGSL requires a multiple of 16 (use vec4-aligned elements or a storage buffer)" path stride
            validateUniform path e
        | Struct(_, fields) ->
            for (n, ft) in fields do validateUniform (path + "." + n) ft
        | _ -> ()


/// A field of a uniform buffer struct.
type WGSLBufferField =
    {
        name    : string
        ctype   : CType
        offset  : int
        size    : int
    }

type WGSLUniformBuffer =
    {
        group   : int
        binding : int
        /// name of the WGSL struct that mirrors the uniform block
        name    : string
        /// name of the `var<uniform>` declaration
        varName : string
        scope   : string option
        fields  : WGSLBufferField list
        size    : int
    }

type WGSLStorageBuffer =
    {
        group   : int
        binding : int
        name    : string
        typeName : string
        access  : string
    }

type WGSLTextureBinding =
    {
        group    : int
        binding  : int
        name     : string
        typeName : string
    }

type WGSLSamplerBinding =
    {
        group   : int
        binding : int
        name    : string
        typeName : string
    }

/// A vertex input or fragment output, as seen by the host.
type WGSLAttribute =
    {
        name     : string
        semantic : string
        location : int
        typeName : string
        ctype    : CType
    }

type WGSLStageInfo =
    {
        stage   : ShaderStage
        entry   : string
        inputs  : WGSLAttribute list
        outputs : WGSLAttribute list
    }

type WGSLShaderInterface =
    {
        stages         : WGSLStageInfo list
        uniformBuffers : WGSLUniformBuffer list
        storageBuffers : WGSLStorageBuffer list
        textures       : WGSLTextureBinding list
        samplers       : WGSLSamplerBinding list
    }

type WGSLShader =
    {
        code  : string
        iface : WGSLShaderInterface
    }

    override x.ToString() =
        String.Join(
            Environment.NewLine,
            "====================== CODE ======================",
            x.code,
            "====================== CODE ======================"
        )

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module WGSLShader =

    /// The set of stages contained in this shader.
    let stages (shader : WGSLShader) =
        shader.iface.stages |> List.map (fun s -> s.stage)
