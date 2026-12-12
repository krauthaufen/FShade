namespace FShade.Tests.WGSL

#nowarn "4321"

open System
open System.IO

open NUnit.Framework

open Aardvark.Base
open FShade
open FShade.Imperative
open FShade.WGSL

module Setup =
    let run () =
        Aardvark.Init()
        Effect.clearCaches()

module Compile =

    let private outputs = Map.ofList [ "Colors", (typeof<V4f>, 0) ]

    /// Compiles the two effects into one WGSL module and drops the source in
    /// /tmp/wgsl so it can be fed to a validator (Deno/naga) or inspected.
    let run (name : string) (vertex : Effect) (fragment : Effect) : WGSLShader =
        Setup.run ()

        let effect = Effect.compose [ vertex; fragment ]

        let module_ =
            effect
            |> Effect.toModule {
                depthRange     = Range1f(-1.0f, 1.0f)
                flipHandedness = false
                lastStage      = ShaderStage.Fragment
                outputs        = outputs
            }

        let shader = module_ |> ModuleCompiler.compileWGSL wgsl

        Directory.CreateDirectory "/tmp/wgsl" |> ignore
        File.WriteAllText(Path.Combine("/tmp/wgsl", name + ".wgsl"), shader.code)

        shader

    /// Same as `run`, but for a single compute shader.
    let runCompute (name : string) (shader : ComputeShader) : WGSLShader =
        Setup.run ()

        let module_ = ComputeShader.toModule shader
        let shader = module_ |> ModuleCompiler.compileWGSL wgsl

        Directory.CreateDirectory "/tmp/wgsl" |> ignore
        File.WriteAllText(Path.Combine("/tmp/wgsl", name + ".wgsl"), shader.code)

        shader

module Tests =

    [<Test>]
    let ``gradient`` () =
        let shader =
            Compile.run "gradient"
                (Effect.ofFunction Shaders.fullscreen)
                (Effect.ofFunction Shaders.gradient)

        StringAssert.Contains("@vertex", shader.code)
        StringAssert.Contains("@fragment", shader.code)
        StringAssert.Contains("struct GlobalsData", shader.code)
        StringAssert.Contains("var<uniform> globals: GlobalsData;", shader.code)

        let buffer = shader.iface.uniformBuffers |> List.find (fun b -> b.scope = Some "Globals")
        Assert.AreEqual(2, buffer.fields.Length)

    [<Test>]
    let ``fullscreen vertex index`` () =
        let shader =
            Compile.run "fullscreenTri"
                (Effect.ofFunction Shaders.fullscreenTri)
                (Effect.ofFunction Shaders.gradient)

        StringAssert.Contains("@builtin(vertex_index)", shader.code)

    [<Test>]
    let ``fragment without inputs has empty parameter list`` () =
        let shader =
            Compile.run "constantFrag"
                (Effect.ofFunction Shaders.fullscreenTri)
                (Effect.ofFunction Shaders.constantFrag)

        StringAssert.Contains("fn fs_main() ->", shader.code)

    [<Test>]
    let ``textured quad`` () =
        let shader =
            Compile.run "textured"
                (Effect.ofFunction Shaders.texturedQuad)
                (Effect.ofFunction Shaders.texturedQuadFrag)

        StringAssert.Contains("texture_2d<f32>", shader.code)
        StringAssert.Contains("sampler", shader.code)
        StringAssert.Contains("textureSample(", shader.code)
        Assert.AreEqual(1, shader.iface.textures.Length)
        Assert.AreEqual(1, shader.iface.samplers.Length)

        let globals = shader.iface.uniformBuffers |> List.find (fun b -> b.scope = Some "Globals")
        let mvp = globals.fields |> List.find (fun f -> f.name = "mvp")
        Assert.AreEqual(0, mvp.offset)
        Assert.AreEqual(64, mvp.size)
        Assert.AreEqual(64, globals.size)

    [<Test>]
    let ``procedural waves`` () =
        let shader =
            Compile.run "waves"
                (Effect.ofFunction Shaders.fullscreen)
                (Effect.ofFunction Shaders.waves)

        StringAssert.Contains("discard;", shader.code)
        StringAssert.Contains("dpdx(", shader.code)
        StringAssert.Contains("dpdy(", shader.code)
        StringAssert.Contains("smoothstep(", shader.code)

        // WGSL layout: vec3 has size 12 / alignment 16, so the following f32
        // starts at offset 12 (not 16 like std140).
        let globals = shader.iface.uniformBuffers |> List.find (fun b -> b.scope = Some "Globals")
        let sun = globals.fields |> List.find (fun f -> f.name = "sunDir")
        let time = globals.fields |> List.find (fun f -> f.name = "time")
        Assert.AreEqual(0, sun.offset)
        Assert.AreEqual(12, sun.size)
        Assert.AreEqual(12, time.offset)
        Assert.AreEqual(16, globals.size)

    [<Test>]
    let ``helper functions`` () =
        let shader =
            Compile.run "helpers"
                (Effect.ofFunction Shaders.fullscreen)
                (Effect.ofFunction Shaders.helperShader)

        StringAssert.Contains("fn helper", shader.code)

    [<Test>]
    let ``ref parameters`` () =
        let shader =
            Compile.run "refParams"
                (Effect.ofFunction Shaders.fullscreen)
                (Effect.ofFunction Shaders.refShader)

        StringAssert.Contains("ptr<function,", shader.code)

    [<Test>]
    let ``fresnel shading`` () =
        let shader =
            Compile.run "shade"
                (Effect.ofFunction Shaders.fullscreen)
                (Effect.ofFunction Shaders.shade)

        StringAssert.Contains("normalize(", shader.code)
        StringAssert.Contains("pow(", shader.code)

    [<Test>]
    let ``loop`` () =
        let shader =
            Compile.run "loop"
                (Effect.ofFunction Shaders.fullscreen)
                (Effect.ofFunction Shaders.accumulate)

        StringAssert.Contains("for (", shader.code)

module ComputeTests =

    let private run (name : string) (shader : ComputeShader) : WGSLShader =
        Compile.runCompute name shader

    [<Test>]
    let ``compute local size`` () =
        let shader = run "computeNop" (ComputeShader.ofFunction V3i.MaxValue Shaders.computeNop)

        StringAssert.Contains("@compute", shader.code)
        StringAssert.Contains("@workgroup_size(8, 4, 2)", shader.code)
        StringAssert.Contains("fn cs_main(", shader.code)

        let stage = shader.iface.stages |> List.exactlyOne
        Assert.AreEqual(ShaderStage.Compute, stage.stage)
        Assert.AreEqual("cs_main", stage.entry)

    [<Test>]
    let ``compute storage buffers and global id`` () =
        let shader = run "computeCopy" (ComputeShader.ofFunction (V3i 64) Shaders.computeCopy)

        StringAssert.Contains("@builtin(global_invocation_id)", shader.code)
        StringAssert.Contains("var<storage, read_write> dst", shader.code)
        StringAssert.Contains("var<storage, read> src", shader.code)
        StringAssert.Contains("cs_global_id = cs_global_id_in;", shader.code)

        Assert.AreEqual(2, shader.iface.storageBuffers.Length)
        let dst = shader.iface.storageBuffers |> List.find (fun b -> b.name = "dst")
        Assert.AreEqual("read_write", dst.access)

    [<Test>]
    let ``compute helper uses builtins`` () =
        let shader = run "computeHelper" (ComputeShader.ofFunction (V3i 64) Shaders.computeHelper)

        StringAssert.Contains("cs_global_id", shader.code)

    [<Test>]
    let ``compute workgroup size`` () =
        let shader = run "computeWorkgroup" (ComputeShader.ofFunction V3i.MaxValue Shaders.computeWorkgroup)

        StringAssert.Contains("const cs_workgroup_size = vec3<i32>(4, 2, 1);", shader.code)

    [<Test>]
    let ``compute shared memory and barrier`` () =
        let shader = run "computeShared" (ComputeShader.ofFunction (V3i 64) Shaders.computeShared)

        StringAssert.Contains("var<workgroup>", shader.code)
        StringAssert.Contains("workgroupBarrier();", shader.code)
        StringAssert.Contains("@builtin(local_invocation_index)", shader.code)

    [<Test>]
    let ``compute scalar shared value`` () =
        let shader = run "computeSharedValue" (ComputeShader.ofFunction (V3i 64) Shaders.computeSharedValue)

        StringAssert.Contains("var<workgroup>", shader.code)
        StringAssert.Contains("workgroupBarrier();", shader.code)

module UnsupportedStageTests =

    let private config (lastStage : ShaderStage) =
        {
            depthRange     = Range1f(-1.0f, 1.0f)
            flipHandedness = false
            lastStage      = lastStage
            outputs        = Map.empty
        }

    let private expectFailure (module_ : Module) (expected : string) =
        let exn = Assert.Throws(fun () -> ModuleCompiler.compileWGSL wgsl module_ |> ignore)
        StringAssert.Contains(expected, exn.Message)

    [<Test>]
    let ``geometry stage is rejected with an explanation`` () =
        Setup.run ()

        let effect =
            Effect.compose [
                Effect.ofFunction Shaders.stageVertex
                Effect.ofFunction Shaders.stageGeometry
            ]

        let module_ = effect |> Effect.toModule (config ShaderStage.Geometry)
        expectFailure module_ "no geometry shader stage"

    [<Test>]
    let ``tessellation stages are rejected with an explanation`` () =
        Setup.run ()

        let effect =
            Effect.compose [
                Effect.ofFunction Shaders.stageVertex
                Effect.ofFunction Shaders.stageTessellation
            ]

        let module_ = effect |> Effect.toModule (config ShaderStage.TessControl)
        expectFailure module_ "no tessellation shader stages"

    [<Test>]
    let ``raytracing stages are rejected with an explanation`` () =
        Setup.run ()

        let effect =
            raytracingEffect {
                raygen Shaders.stageRaygen
            }

        let module_ = RaytracingEffect.toModule effect
        expectFailure module_ "no raytracing pipeline"
