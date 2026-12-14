namespace FShade

open System
open System.Reflection
open System.Collections.Concurrent

open FShade
open FShade.Imperative
open FShade.WGSL

/// The WebGPU backend. It lowers an imperative `Module` to a WGSL source
/// string plus a reflected interface (bindings, offsets, vertex attributes).
///
///     effect |> Effect.toModule config
///            |> ModuleCompiler.compileWGSL wgsl
///
/// Vertex, fragment and compute stages are available. FShade's samplers are
/// always split into a `texture_*` and a `sampler` binding, since WGSL has no
/// combined samplers.
type WGSLBackend private(config : Config) =
    inherit Compiler.Backend()

    static let table = ConcurrentDictionary<Config, WGSLBackend>()

    member x.Config = config

    static member Create (config : Config) =
        table.GetOrAdd(config, fun config -> WGSLBackend(config))

    override x.TryGetIntrinsicMethod (c : MethodInfo) =
        match c with
        | Intrinsics.IntrinsicFunction f -> Some f
        | _ ->
            match Intrinsics.tryGetTextureCall c with
            | Some f -> Some f
            | None -> c.Intrinsic<WGSLIntrinsicAttribute>()

    override x.TryGetIntrinsicCtor (_ : ConstructorInfo) = None

    override x.TryGetIntrinsicType (t : Type) =
        Intrinsics.tryGetType t

[<AutoOpen>]
module WGSLBackends =

    /// Default WebGPU backend: every binding lives in group 0.
    let wgsl =
        { Config.group = 0 }

    [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
    module ModuleCompiler =

        /// WebGPU only has vertex, fragment and compute stages.
        let private checkStages (module_ : Module) =
            for e in module_.Entries do
                let stage =
                    e.decorations |> List.tryPick (function EntryDecoration.Stages s -> Some s.Stage | _ -> None)

                match stage with
                | None | Some (ShaderStage.Vertex | ShaderStage.Fragment | ShaderStage.Compute) -> ()
                | Some ShaderStage.Geometry ->
                    raise (WGSLUnsupportedException "[WGSL] WebGPU has no geometry shader stage. Generate the extra geometry in a compute shader (write the vertices to a storage buffer) and draw it with drawIndirect.")
                | Some (ShaderStage.TessControl | ShaderStage.TessEval) ->
                    raise (WGSLUnsupportedException "[WGSL] WebGPU has no tessellation shader stages. Tessellate in a compute shader (or on the CPU) and draw the resulting vertices.")
                | Some s ->
                    raise (WGSLUnsupportedException (sprintf "[WGSL] WebGPU has no raytracing pipeline (%A): the acceleration-structure and ray-query proposals are not shipped. Use a compute shader with explicit BVH traversal, or compile this effect with the GLSL backend." s))

        /// Compiles a linked `Module` into WGSL source and its reflected interface.
        /// Raises a `WGSLUnsupportedException` when the module uses a feature
        /// that WGSL / WebGPU does not provide.
        let compileWGSL (config : Config) (module_ : Module) =
            checkStages module_

            let backend = WGSLBackend.Create config :> Compiler.Backend

            module_
            |> ModuleCompiler.compile backend
            |> Assemble.assemble config
