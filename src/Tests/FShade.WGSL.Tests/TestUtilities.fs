namespace FShade.Tests

#nowarn "4321"

open System
open NUnit.Framework
open Aardvark.Base
open FShade
open FShade.WGSL

type Setup() =
    static let initialized = ref false

    static member Run() =
        lock initialized (fun () ->
            if not initialized.Value then
                Aardvark.Init()
                initialized.Value <- true
            Effect.clearCaches()
        )

/// Compiles shaders to WGSL and validates them with Dawn (see `WGSLValidator`).
module WGSL =

    let private withLineNumbers (code : string) =
        code.Split('\n') |> Array.mapi (fun i l -> sprintf "%4d: %s" (i + 1) l) |> String.concat "\n"

    let print (shader : WGSLShader) =
        Console.WriteLine("====================== CODE ======================")
        Console.WriteLine(withLineNumbers shader.code)
        Console.WriteLine("====================== CODE ======================")

    /// Validates the shader and fails the test when Dawn rejects it.
    let shouldBeValid (shader : WGSLShader) =
        print shader
        match WGSLValidator.validate shader with
        | [] -> ()
        | errors -> failwithf "ERROR: invalid WGSL:\n%s" (String.concat "\n" errors)

    let compileWithOutputs (outputs : (string * Type) list) (e : list<Effect>) =
        let e = Effect.compose e

        let lastStage =
            e.LastShader
            |> Option.map _.shaderStage
            |> Option.defaultValue ShaderStage.Fragment

        e
        |> Effect.toModule {
            depthRange     = Range1f(-1.0f, 1.0f)
            flipHandedness = false
            lastStage      = lastStage
            outputs        = outputs |> List.mapi (fun i (n, t) -> n, (t, i)) |> Map.ofList
        }
        |> ModuleCompiler.compileWGSL wgsl

    let compile (e : list<Effect>) =
        let e = Effect.compose e

        let outputs =
            e.LastShader
            |> Option.map (fun s -> s.shaderOutputs |> Map.map (fun _ v -> v.paramType) |> Map.toList)
            |> Option.defaultValue [ "Colors", typeof<V4f> ]

        compileWithOutputs outputs [ e ]

    let compileCompute (c : ComputeShader) =
        c |> ComputeShader.toModule |> ModuleCompiler.compileWGSL wgsl

    let private collect =
        match Environment.GetEnvironmentVariable "FSHADE_WGSL_COLLECT" with
        | null | "" -> None
        | f -> Some f

    let private run (compile : unit -> WGSLShader) =
        match collect with
        | None -> compile () |> shouldBeValid
        | Some file ->
            let site =
                let st = System.Diagnostics.StackTrace(true)
                st.GetFrames()
                |> Array.tryPick (fun f ->
                    let n = f.GetFileName()
                    if isNull n || n.EndsWith "TestUtilities.fs" then None
                    else Some (sprintf "%s:%d" (IO.Path.GetFileName n) (f.GetFileLineNumber())))
                |> Option.defaultValue "?"
            let log (kind : string) (msg : string) =
                lock collect (fun () -> IO.File.AppendAllText(file, sprintf "%s\t%s\t%s\n" kind site (msg.Replace("\n", " | ").Replace("\r", ""))))
            try
                let shader = compile ()
                match WGSLValidator.validate shader with
                | [] -> log "OK" ""
                | errors -> log "INVALID" (String.concat " | " errors)
            with
            | :? WGSLUnsupportedException as e -> log "UNSUPPORTED" e.Message
            | e -> log "ERROR" e.Message

    /// Compiles the effects to WGSL and checks that Dawn accepts the result.
    let shouldCompile (e : list<Effect>) =
        Setup.Run()
        run (fun () -> compile e)

    /// Compiles the compute shader to WGSL and checks that Dawn accepts the result.
    let shouldCompileCompute (c : ComputeShader) =
        Setup.Run()
        run (fun () -> compileCompute c)

    /// Checks that the backend rejects the effects because they use a feature
    /// WGSL / WebGPU does not have.
    let shouldBeUnsupported (e : list<Effect>) =
        Setup.Run()
        Assert.Throws<WGSLUnsupportedException>(fun () -> compile e |> ignore) |> ignore

    let shouldBeUnsupportedCompute (c : ComputeShader) =
        Setup.Run()
        Assert.Throws<WGSLUnsupportedException>(fun () -> compileCompute c |> ignore) |> ignore
