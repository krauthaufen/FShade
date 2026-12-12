namespace FShade

open System
open System.Reflection
open System.Collections.Concurrent

open Aardvark.Base

open FShade
open FShade.Imperative
open FShade.GLSL
open FShade.GLSL.Utilities
open FShade.WGSL

/// The WebGPU backend. It lowers an imperative `Module` to a WGSL source
/// string plus a reflected interface (bindings, offsets, vertex attributes).
///
/// The pipeline mirrors the GLSL backend:
///
///     effect |> Effect.toModule config
///            |> ModuleCompiler.compileWGSL wgsl
///
/// Only vertex and fragment stages are implemented so far; textures and
/// samplers are always split (WGSL requires separate `texture_*` and
/// `sampler` bindings).
type WGSLBackend private(config : Config) =
    inherit Compiler.Backend()

    static let table = ConcurrentDictionary<Config, WGSLBackend>()

    member x.Config = config

    static member Create (config : Config) =
        table.GetOrAdd(config, fun config -> WGSLBackend(config))

    override x.TryGetIntrinsicMethod (c : MethodInfo) =
        match c with
            | IntrinsicFunction f -> Some f
            | TextureLookup (fmt, exts, isSampler) ->
                Some { CIntrinsic.tagged fmt with additional = exts; isSamplerFunction = isSampler }
            | _ -> c.Intrinsic<GLSLIntrinsicAttribute>()

    override x.TryGetIntrinsicCtor (_ : ConstructorInfo) = None

    override x.TryGetIntrinsicType (t : Type) =
        match t with
            | SamplerType(dim, arr, shadow, ms, valueType) ->
                let dimStr =
                    match dim with
                        | SamplerDimension.Sampler1d -> "1D"
                        | SamplerDimension.Sampler2d -> "2D"
                        | SamplerDimension.Sampler3d -> "3D"
                        | SamplerDimension.SamplerCube -> "Cube"
                        | _ -> failwith "[WGSL] unsupported sampler dimension"

                let shadowSuffix = if shadow then "Shadow" else ""
                let msSuffix = if ms then "MS" else ""
                let typePrefix =
                    match valueType.Name with
                        | "V4i" -> "i"
                        | "V4ui" -> "u"
                        | _ -> ""

                let name =
                    if arr then sprintf "%ssampler%s%sArray%s" typePrefix dimStr msSuffix shadowSuffix
                    else sprintf "%ssampler%s%s%s" typePrefix dimStr msSuffix shadowSuffix

                Some {
                    intrinsicTypeName = name
                    tag =
                        GLSLTextureLike.GLSLSampler {
                            original = t
                            dimension = dim
                            isShadow = shadow
                            isArray = arr
                            isMS = ms
                            valueType = GLSLType.ofCType true (CType.ofType x valueType)
                        }
                }

            | ImageType(tFmt, dim, arr, ms, valueType) ->
                let dimStr =
                    match dim with
                        | SamplerDimension.Sampler1d -> "1D"
                        | SamplerDimension.Sampler2d -> "2D"
                        | SamplerDimension.Sampler3d -> "3D"
                        | SamplerDimension.SamplerCube -> "Cube"
                        | _ -> failwith "[WGSL] unsupported image dimension"

                let msSuffix = if ms then "MS" else ""
                let typePrefix =
                    match valueType.Name with
                        | "V4i" -> "i"
                        | "V4ui" -> "u"
                        | _ -> ""

                let name =
                    if arr then sprintf "%simage%s%sArray" typePrefix dimStr msSuffix
                    else sprintf "%simage%s%s" typePrefix dimStr msSuffix

                Some {
                    intrinsicTypeName = name
                    tag =
                        GLSLTextureLike.GLSLImage {
                            original = t
                            dimension = dim
                            format = ImageFormat.ofFormatType tFmt
                            isArray = arr
                            isMS = ms
                            valueType = GLSLType.ofCType true (CType.ofType x valueType)
                        }
                }

            | _ ->
                None

[<AutoOpen>]
module WGSLBackends =

    /// Default WebGPU backend: every binding lives in group 0.
    let wgsl =
        { Config.group = 0 }

    [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
    module ModuleCompiler =

        /// Compiles a linked `Module` into WGSL source and its reflected interface.
        let compileWGSL (config : Config) (module_ : Module) =
            let backend = WGSLBackend.Create config :> Compiler.Backend

            let cModule =
                module_
                |> ModuleCompiler.compile backend
                |> SamplerSplitter.splitTexturesAndSamplers

            Assemble.assemble config cModule
