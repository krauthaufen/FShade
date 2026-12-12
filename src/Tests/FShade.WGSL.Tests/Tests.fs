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
