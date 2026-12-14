namespace FShade.WGSL

open System

open FShade
open FShade.Imperative

/// The scalar component types WGSL can express on the wire.
[<RequireQualifiedAccess>]
type WGSLScalar =
    | F32
    | I32
    | U32
    | Bool

/// A WGSL texture type.
type WGSLTextureType =
    {
        dimension  : SamplerDimension
        isArray    : bool
        /// Depth texture (sampled with a comparison sampler).
        isShadow   : bool
        isMS       : bool
        sampleType : WGSLScalar
    }

/// Tag of the intrinsic type that represents one of FShade's (combined)
/// samplers. WGSL has no combined samplers, so each one becomes a texture
/// binding plus a sampler binding.
type WGSLSamplerType =
    {
        texture : WGSLTextureType
    }

/// A WGSL type together with the information needed to compute host-side
/// buffer layouts. `Struct` carries its fields so that sizes/offsets can be
/// computed without looking anything up.
type WGSLType =
    | Scalar of WGSLScalar
    | Vector of dim : int * elem : WGSLScalar
    /// `mat{cols}x{rows}<f32>`, in WGSL terms.
    | Matrix of cols : int * rows : int
    | Array of element : WGSLType * length : int option
    | Struct of name : string * fields : (string * WGSLType) list
    | Texture of WGSLTextureType
    | Sampler of isComparison : bool
    /// An FShade sampler: a texture and a sampler binding.
    | CombinedSampler of WGSLTextureType
    | Void

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module WGSLType =

    let scalarName (s : WGSLScalar) =
        match s with
        | WGSLScalar.F32 -> "f32"
        | WGSLScalar.I32 -> "i32"
        | WGSLScalar.U32 -> "u32"
        | WGSLScalar.Bool -> "bool"

    let private textureName (t : WGSLTextureType) =
        let sampleType = scalarName t.sampleType

        if t.isShadow then
            match t.dimension, t.isArray, t.isMS with
            | SamplerDimension.Sampler2d, false, false -> "texture_depth_2d"
            | SamplerDimension.Sampler2d, true,  false -> "texture_depth_2d_array"
            | SamplerDimension.SamplerCube, false, false -> "texture_depth_cube"
            | SamplerDimension.SamplerCube, true, false -> "texture_depth_cube_array"
            | SamplerDimension.Sampler2d, false, true -> "texture_depth_multisampled_2d"
            | d, a, m -> unsupported "shadow samplers of this kind do not exist in WGSL (%A, array = %b, multisampled = %b)" d a m
        else
            match t.dimension, t.isArray, t.isMS with
            | SamplerDimension.Sampler1d, false, false -> sprintf "texture_1d<%s>" sampleType
            | SamplerDimension.Sampler2d, false, false -> sprintf "texture_2d<%s>" sampleType
            | SamplerDimension.Sampler2d, true,  false -> sprintf "texture_2d_array<%s>" sampleType
            | SamplerDimension.Sampler2d, false, true  -> sprintf "texture_multisampled_2d<%s>" sampleType
            | SamplerDimension.Sampler3d, false, false -> sprintf "texture_3d<%s>" sampleType
            | SamplerDimension.SamplerCube, false, false -> sprintf "texture_cube<%s>" sampleType
            | SamplerDimension.SamplerCube, true, false -> sprintf "texture_cube_array<%s>" sampleType
            | d, a, m -> unsupported "samplers of this kind do not exist in WGSL (%A, array = %b, multisampled = %b)" d a m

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
        | CombinedSampler _ -> failwith "[WGSL] internal error: combined samplers have no WGSL type"
        | Void -> "void"

    let private roundUp (alignment : int) (value : int) =
        if alignment <= 1 then value
        else ((value + alignment - 1) / alignment) * alignment

    /// (size, alignment) following the WGSL address-space layout rules.
    /// Arrays are laid out with a stride of roundUp(align, size), which is what
    /// WGSL does for both uniform and storage address spaces. Struct-typed
    /// members are always aligned and padded to 16 bytes (see `memberLayout`).
    let rec sizeAlign (t : WGSLType) : int * int =
        match t with
        | Scalar (WGSLScalar.F32 | WGSLScalar.I32 | WGSLScalar.U32) -> 4, 4
        | Scalar WGSLScalar.Bool | Vector(_, WGSLScalar.Bool) ->
            unsupported "bool is not host-shareable in WGSL: use an integer in buffers"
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
            unsupported "a runtime-sized array has no static size: it is only valid as a storage buffer"
        | Struct(_, fields) ->
            let mutable offset = 0
            let mutable alignment = 1
            for (_, ft) in fields do
                let s, a = memberLayout ft
                alignment <- max alignment a
                offset <- roundUp a offset + s
            roundUp alignment offset, alignment
        | Texture _ | Sampler _ | CombinedSampler _ -> unsupported "textures and samplers cannot be stored in buffers or structs"
        | Void -> 0, 1

    /// (size, alignment) of a struct member. The uniform address space
    /// requires nested structs to be aligned to 16 bytes and to occupy a
    /// multiple of 16 bytes; the backend emits `@align(16) @size(n)` for every
    /// struct-typed member so that one struct definition works everywhere.
    and memberLayout (t : WGSLType) : int * int =
        match t with
        | Struct _ ->
            let s, a = sizeAlign t
            roundUp 16 s, max 16 a
        | _ -> sizeAlign t

    /// The attributes a struct member of the given type needs (see `memberLayout`).
    let memberAttributes (t : WGSLType) =
        match t with
        | Struct _ ->
            let s, a = memberLayout t
            sprintf "@align(%d) @size(%d) " a s
        | _ -> ""

    let size (t : WGSLType) = fst (sizeAlign t)
    let align (t : WGSLType) = snd (sizeAlign t)

    /// Offsets of the struct fields, following WGSL rules.
    let structFields (fields : (string * WGSLType) list) =
        let mutable cursor = 0
        fields |> List.map (fun (n, ft) ->
            let s, a = memberLayout ft
            let offset = roundUp a cursor
            let field = (n, ft, offset, s)
            cursor <- offset + s
            field
        )

    let private scalarOfCType (t : CType) =
        match t with
        | CType.CFloat 32 -> WGSLScalar.F32
        | CType.CInt(true, 32) -> WGSLScalar.I32
        | CType.CInt(false, 32) -> WGSLScalar.U32
        | CType.CBool -> WGSLScalar.Bool
        | CType.CFloat _ -> unsupported "WGSL has 32-bit floats only (%A): use float32 types in shaders" t
        | CType.CInt _ -> unsupported "WGSL has 32-bit integers only (%A)" t
        | _ -> failwithf "[WGSL] invalid scalar type %A" t

    let rec ofCType (t : CType) : WGSLType =
        match t with
        | CType.CBool | CType.CInt _ | CType.CFloat _ -> Scalar (scalarOfCType t)
        | CType.CVoid -> Void
        | CType.CColor(et, d) | CType.CVector(et, d) -> Vector(d, scalarOfCType et)
        | CType.CMatrix(et, rows, cols) ->
            match et with
            // FShade matrices are row-major and are uploaded as they are, so a
            // WGSL column holds a row of the matrix (see `CMulMatVec`).
            | CType.CFloat 32 -> Matrix(rows, cols)
            | CType.CFloat _ -> unsupported "WGSL has 32-bit floats only (%A): use float32 types in shaders" t
            | _ -> unsupported "WGSL has float matrices only (%A)" t
        | CType.CArray(et, n) -> Array(ofCType et, Some n)
        | CType.CPointer(_, et) -> Array(ofCType et, None)
        | CType.CStruct(n, fields) ->
            Struct(n, fields |> List.map (fun (ft, fn) -> Keywords.sanitize fn, ofCType ft))
        | CType.CIntrinsic i ->
            match i.tag with
            | :? WGSLSamplerType as s -> CombinedSampler s.texture
            | _ -> failwithf "[WGSL] unsupported intrinsic type %A" i

    /// WGSL requires array elements in the uniform address space to have a
    /// stride that is a multiple of 16 bytes. Report the first violation with
    /// enough context to fix it.
    let rec validateUniform (path : string) (t : WGSLType) =
        match t with
        | Array(e, Some _) ->
            let s, a = sizeAlign e
            let stride = roundUp a s
            if stride % 16 <> 0 then
                unsupported "uniform member '%s' is an array with element stride %d; WGSL requires a multiple of 16 (use vec4-aligned elements or a storage buffer)" path stride
            validateUniform path e
        | Struct(_, fields) ->
            for (n, ft) in fields do validateUniform (path + "." + n) ft
        | _ -> ()


/// A field of a uniform buffer struct.
type WGSLBufferField =
    {
        name    : string
        ctype   : CType
        /// WGSL type of the field. `bool` uniforms are stored as `u32`.
        typeName : string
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
        /// size of the buffer in bytes (a multiple of its alignment)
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
        /// name of the WGSL variable
        name     : string
        typeName : string
        /// name of the FShade sampler this texture belongs to
        sampler  : string
        /// semantic of the texture to bind (if known)
        texture  : string option
    }

type WGSLSamplerBinding =
    {
        group    : int
        binding  : int
        /// name of the WGSL variable
        name     : string
        typeName : string
        /// name of the FShade sampler this binding belongs to
        sampler  : string
        /// sampler state to create the `GPUSampler` from (if known)
        state    : SamplerState option
    }

/// A vertex input or fragment output, as seen by the host.
type WGSLAttribute =
    {
        name     : string
        semantic : string
        /// `@location` of the attribute, -1 for builtins
        location : int
        typeName : string
        ctype    : CType
        /// `@interpolate(...)` arguments, if any (e.g. "flat")
        interpolation : string option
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
