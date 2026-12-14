namespace FShade.Tests

open System
open System.Diagnostics
open System.IO
open System.Runtime.InteropServices
open System.Text.Json
open System.Text.Json.Nodes

open FShade
open FShade.WGSL

/// Validates generated WGSL with Dawn (Tint), the implementation Chromium
/// ships. A single Node process (see `validator/validate.mjs`) is kept alive
/// for the whole test run; it uses Dawn's null backend, so no GPU is needed.
///
/// Set `FSHADE_WGSL_VALIDATOR=off` to skip validation (e.g. without Node).
module WGSLValidator =

    let private directory = Path.Combine(__SOURCE_DIRECTORY__, "validator")

    let private enabled =
        match Environment.GetEnvironmentVariable "FSHADE_WGSL_VALIDATOR" with
        | null -> true
        | v -> not (v.Equals("off", StringComparison.OrdinalIgnoreCase) || v = "0")

    let private run (file : string) (args : string) =
        let isWindows = RuntimeInformation.IsOSPlatform OSPlatform.Windows
        let info =
            if isWindows then ProcessStartInfo("cmd.exe", sprintf "/c %s %s" file args)
            else ProcessStartInfo(file, args)
        info.WorkingDirectory <- directory
        info.UseShellExecute <- false
        info.RedirectStandardOutput <- true
        info.RedirectStandardError <- true
        info.RedirectStandardInput <- true
        info.CreateNoWindow <- true
        Process.Start info

    /// Dawn may print diagnostics to stdout; answers carry a prefix.
    let private readReply (p : Process) =
        let mutable result = null
        while isNull result do
            let line = p.StandardOutput.ReadLine()
            if isNull line then failwith "the WGSL validator exited unexpectedly"
            if line.StartsWith "@fshade " then result <- line.Substring 8
        result

    let private proc =
        lazy (
            if not (Directory.Exists(Path.Combine(directory, "node_modules", "webgpu"))) then
                use npm = run "npm" "ci --no-audit --no-fund"
                npm.StandardInput.Close()
                let out = npm.StandardOutput.ReadToEndAsync()
                let err = npm.StandardError.ReadToEnd()
                npm.WaitForExit()
                if npm.ExitCode <> 0 then
                    failwithf "could not install the WGSL validator (npm ci in %s):\n%s\n%s" directory out.Result err

            let p =
                let info = ProcessStartInfo("node", "validate.mjs")
                info.WorkingDirectory <- directory
                info.UseShellExecute <- false
                info.RedirectStandardOutput <- true
                info.RedirectStandardError <- true
                info.RedirectStandardInput <- true
                info.CreateNoWindow <- true
                try Process.Start info
                with e -> failwithf "could not start the WGSL validator: Node.js is required (%s). Set FSHADE_WGSL_VALIDATOR=off to skip validation." e.Message

            // Dawn prints warnings to stderr; drain it so the pipe never blocks.
            p.ErrorDataReceived.Add ignore
            p.BeginErrorReadLine()

            let ready = readReply p
            if not (ready.Contains "ready") then
                failwithf "the WGSL validator did not start: %s" ready

            AppDomain.CurrentDomain.ProcessExit.Add(fun _ -> try p.Kill() with _ -> ())
            p
        )

    let private vertexFormat (typeName : string) =
        match typeName with
        | "f32" -> Some "float32"
        | "vec2<f32>" -> Some "float32x2"
        | "vec3<f32>" -> Some "float32x3"
        | "vec4<f32>" -> Some "float32x4"
        | "i32" -> Some "sint32"
        | "vec2<i32>" -> Some "sint32x2"
        | "vec3<i32>" -> Some "sint32x3"
        | "vec4<i32>" -> Some "sint32x4"
        | "u32" -> Some "uint32"
        | "vec2<u32>" -> Some "uint32x2"
        | "vec3<u32>" -> Some "uint32x3"
        | "vec4<u32>" -> Some "uint32x4"
        | _ -> None

    let private targetFormat (typeName : string) =
        if typeName.Contains "i32" then "r32sint"
        elif typeName.Contains "u32" then "r32uint"
        else "r32float"

    let mutable private nextId = 0

    /// Returns the validation errors of the shader (empty when it is valid).
    /// Besides the module itself, a render or compute pipeline is created so
    /// that the stage interfaces are checked as well.
    let validate (shader : WGSLShader) : list<string> =
        if not enabled then []
        else
            lock proc (fun () ->
                let p = proc.Value
                nextId <- nextId + 1

                let req = JsonObject()
                req.["id"] <- JsonValue.Create nextId
                req.["code"] <- JsonValue.Create shader.code

                for s in shader.iface.stages do
                    match s.stage with
                    | ShaderStage.Vertex ->
                        req.["vertex"] <- JsonValue.Create s.entry
                        let attributes = JsonArray()
                        for i in s.inputs do
                            match vertexFormat i.typeName with
                            | Some format when i.location >= 0 ->
                                let a = JsonObject()
                                a.["location"] <- JsonValue.Create i.location
                                a.["format"] <- JsonValue.Create format
                                attributes.Add a
                            | _ -> ()
                        req.["attributes"] <- attributes

                    | ShaderStage.Fragment ->
                        req.["fragment"] <- JsonValue.Create s.entry
                        let targets = JsonArray()
                        for o in s.outputs do
                            if o.location >= 0 then
                                let t = JsonObject()
                                t.["location"] <- JsonValue.Create o.location
                                t.["format"] <- JsonValue.Create (targetFormat o.typeName)
                                targets.Add t
                        req.["targets"] <- targets

                    | ShaderStage.Compute ->
                        req.["compute"] <- JsonValue.Create s.entry

                    | _ -> ()

                p.StandardInput.WriteLine(req.ToJsonString())
                p.StandardInput.Flush()

                let res = JsonNode.Parse(readReply p)
                [ for e in res.["errors"].AsArray() -> e.GetValue<string>() ]
            )
