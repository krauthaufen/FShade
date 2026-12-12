module Program

open System
open System.IO

open Aardvark.Base
open FShade
open FShade.WGSL
open FShade.Tests.WGSL

/// Scratch entry point: compiles every sample shader and prints the WGSL so it
/// can be validated with Deno/naga without running the test suite.
[<EntryPoint>]
let main _ =
    Aardvark.Init()

    let shaders =
        [
            "gradient", Compile.run "gradient" (Effect.ofFunction Shaders.fullscreen) (Effect.ofFunction Shaders.gradient)
            "fullscreenTri", Compile.run "fullscreenTri" (Effect.ofFunction Shaders.fullscreenTri) (Effect.ofFunction Shaders.gradient)
            "textured", Compile.run "textured" (Effect.ofFunction Shaders.texturedQuad) (Effect.ofFunction Shaders.texturedQuadFrag)
            "waves", Compile.run "waves" (Effect.ofFunction Shaders.fullscreen) (Effect.ofFunction Shaders.waves)
            "loop", Compile.run "loop" (Effect.ofFunction Shaders.fullscreen) (Effect.ofFunction Shaders.accumulate)
            "computeNop", Compile.runCompute "computeNop" (ComputeShader.ofFunction V3i.MaxValue Shaders.computeNop)
            "computeCopy", Compile.runCompute "computeCopy" (ComputeShader.ofFunction (V3i 64) Shaders.computeCopy)
            "computeShared", Compile.runCompute "computeShared" (ComputeShader.ofFunction (V3i 64) Shaders.computeShared)
        ]

    for (name, shader) in shaders do
        Console.WriteLine("==================== {0} ====================", name)
        Console.WriteLine(shader.code)

        Console.WriteLine("---- interface ----")
        for b in shader.iface.uniformBuffers do
            Console.WriteLine("uniform buffer {0} (group {1}, binding {2}, {3} bytes)", b.name, b.group, b.binding, b.size)
            for f in b.fields do
                Console.WriteLine("    {0} @ {1} ({2} bytes)", f.name, f.offset, f.size)
        for t in shader.iface.textures do
            Console.WriteLine("texture {0}: {1} (group {2}, binding {3})", t.name, t.typeName, t.group, t.binding)
        for s in shader.iface.samplers do
            Console.WriteLine("sampler {0}: {1} (group {2}, binding {3})", s.name, s.typeName, s.group, s.binding)
        for st in shader.iface.stages do
            Console.WriteLine("stage {0} entry {1}", st.stage, st.entry)
            for i in st.inputs do
                Console.WriteLine("    in  {0} ({1}) location {2} : {3}", i.semantic, i.name, i.location, i.typeName)
            for o in st.outputs do
                Console.WriteLine("    out {0} ({1}) location {2} : {3}", o.semantic, o.name, o.location, o.typeName)

    printfn "wrote %d shader(s) to /tmp/wgsl" shaders.Length
    0
