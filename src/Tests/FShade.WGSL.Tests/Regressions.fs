/// Shaders that the first version of the WGSL backend translated to invalid
/// or wrong code. Every one of them has to pass the Dawn validator.
module Regressions

open System
open Aardvark.Base
open FShade
open FShade.Imperative
open FShade.WGSL
open FShade.Tests
open NUnit.Framework
open FsUnit
open Microsoft.FSharp.Quotations

type UniformScope with
    member x.shift : int = uniform?Globals?shift
    member x.m34 : M34f = uniform?Globals?m34
    member x.m33 : M33f = uniform?Globals?m33
    member x.mvp : M44f = uniform?Globals?mvp
    member x.flag : bool = uniform?Flags?flag
    member x.noScope : V4f = uniform?noScope
    member x.vals : int[] = uniform?StorageBuffer?vals

let diffuse = sampler2d { texture uniform?DiffuseTexture; filter Filter.MinMagLinear }
let shadow = sampler2dShadow { texture uniform?ShadowTexture; filter Filter.MinMagLinear; comparison ComparisonFunction.LessOrEqual }

type V = { [<Position>] pos : V4f; [<Semantic("TexCoord")>] tc : V2f }
type VI = { [<Position>] pos : V4f; [<Semantic("TexCoord")>] tc : V2f; [<Semantic("Idx")>] idx : int }
type VFlat = { [<Position>] pos : V4f; [<Semantic("TexCoord"); Interpolation(InterpolationMode.Flat)>] tc : V2f }
type VFC = { [<Position>] pos : V4f; [<FragCoord>] fc : V4f; [<Semantic("TexCoord")>] tc : V2f }
type VPS = { [<Position>] pos : V4f; [<PointSize>] ps : float32; [<Semantic("TexCoord")>] tc : V2f }
type FD = { [<Color>] c : V4f; [<Depth>] d : float32 }

let vs (v : V) = vertex { return v }
let vsIdx (v : V) = vertex { return { pos = v.pos; tc = v.tc; idx = int v.tc.X } }
let fsIdx (v : VI) = fragment { return V4f(float32 v.idx) }
let vsFlat (v : VFlat) = vertex { return v }
let fsFlat (v : VFlat) = fragment { return V4f(v.tc, 0.0f, 1.0f) }
let vsPS (v : V) = vertex { return { pos = v.pos; ps = 2.0f; tc = v.tc } }
let fsFC (v : VFC) = fragment { return V4f(v.fc.XY * v.tc, 0.0f, 1.0f) }
let fsDepth (v : V) = fragment { return { c = V4f.IIII; d = v.tc.X } }

let vecEq (v : V) = fragment { if v.tc = V2f(0.5f, 0.5f) then return V4f.IIII else return V4f.OOOO }
let vecNeq (v : V) = fragment { if v.tc <> V2f(0.5f, 0.5f) then return V4f.IIII else return V4f.OOOO }
let shiftVar (v : V) = fragment { let a = (1 <<< uniform.shift) ||| (256 >>> uniform.shift) in return V4f(float32 a) }
let texSize (v : V) = fragment { let s = diffuse.Size in let l = diffuse.MipMapLevels in return V4f(float32 s.X, float32 s.Y, float32 l, 1.0f) }
let texVs (v : V) = vertex { let c = diffuse.SampleLevel(v.tc, 0.0f) in return { v with pos = v.pos + c } }
let texVsImplicit (v : V) = vertex { let c = diffuse.Sample(v.tc) in return { v with pos = v.pos + c } }
let texInIf (v : V) = fragment { if v.tc.X > 0.5f then return diffuse.Sample(v.tc) else return V4f.OOOO }
let texFetch (v : V) = fragment { return diffuse.[V2i(1,2)] + diffuse.Read(V2i(1,2), 1) }
let texOffset (v : V) = fragment { return diffuse.SampleOffset(v.tc, V2i(1,1)) }
let texBias (v : V) = fragment { return diffuse.Sample(v.tc, 1.0f) }
let texGather (v : V) = fragment { return diffuse.Gather(v.tc, 0) }
let shadowS (v : V) = fragment { let d = shadow.Sample(v.tc, 0.5f) in return V4f(d) }
let swizzleWrite (v : V) = fragment { let mutable c = V4f.OOOO in c.XY <- v.tc; c.Z <- 1.0f; return c }
let m34 (v : V) = fragment { let p = uniform.m34 * V4f(v.tc, 0.0f, 1.0f) in return V4f(p, 1.0f) }
let m33 (v : V) = fragment {
    let m = uniform.m33
    let a = m.C0 + m.R1 + V3f(m.M01, m.M12, m.M20)
    let t = m.Transposed * a
    let n = M33f(1.0f,2.0f,3.0f,4.0f,5.0f,6.0f,7.0f,8.0f,9.0f) * t
    return V4f(n * m.Determinant, 1.0f) }
let m33rows (v : V) = fragment { let m = M33f.FromRows(V3f.IOO, V3f.OIO, V3f(v.tc, 1.0f)) in let c = M33f.FromCols(V3f.IOO, V3f.OIO, V3f(v.tc, 1.0f)) in return V4f(m * c * V3f.III, 1.0f) }
let mInv (v : V) = fragment { return uniform.mvp.Inverse * V4f(v.tc, 0.0f, 1.0f) }
let m44to33 (v : V) = fragment { let m = uniform.mvp.UpperLeftM33() in return V4f(m * V3f.III, 1.0f) }
let clampVec (v : V) = fragment { let a = clamp 0.0f 1.0f (V3f(v.tc, 0.0f)) in return V4f(a, 1.0f) }
let saturateVec (v : V) = fragment { let a = saturate (V3f(v.tc, 0.0f)) in return V4f(a, 1.0f) }
let powVec (v : V) = fragment { let a = pow (V3f(v.tc, 0.0f)) 2.0f in return V4f(a, 1.0f) }
let powVec2 (v : V) = fragment { let a = (V3f(v.tc, 0.0f)) ** V3f(2.0f) in return V4f(a, 1.0f) }
let lerpVec (v : V) = fragment { let a = lerp V3f.OOO V3f.III v.tc.X in return V4f(a, 1.0f) }
let minVec (v : V) = fragment { let a = min (V3f(v.tc, 0.0f)) V3f.III in let b = max a.X 0.5f in return V4f(a, b) }
let fmod (v : V) = fragment { let a = v.tc.X % 0.3f in let b = (int v.tc.Y) % 3 in return V4f(a, float32 b, 0.0f, 1.0f) }
let infLit (v : V) = fragment { let a = if v.tc.X > 0.5f then Single.PositiveInfinity else 0.0f in return V4f(a) }
let nanCheck (v : V) = fragment { if Single.IsNaN v.tc.X || Single.IsInfinity v.tc.Y then return V4f.IIII else return V4f.OOOO }
let sgn (v : V) = fragment { let a = sign v.tc.X in let b = sign (int v.tc.Y) in let c = abs (int v.tc.Y) in return V4f(float32 a, float32 b, float32 c, 1.0f) }
let boolUniform (v : V) = fragment { if uniform.flag then return V4f.IIII else return V4f.OOOO }
let noScope (v : V) = fragment { return uniform.noScope }
let localNamedOutput (v : V) = fragment {
    let mutable output = v.tc.X
    let mutable input = 2.0f
    if v.tc.Y > 0.5f then
        output <- output + input
        input <- 1.0f
    return V4f(output, input, 0.0f, 1.0f) }
let whileLoop (v : V) = fragment {
    let mutable i = 0
    let mutable s = 0.0f
    while i < 10 do
        s <- s + v.tc.X
        i <- i + 1
    return V4f(s) }
let uintOps (v : V) = fragment { let a = uint32 v.tc.X in let b = a * 3u + 7u in let c = int b - 5 in return V4f(float32 c) }
let ssboFrag (v : V) = fragment { let a = uniform.vals.[int v.tc.X] in return V4f(float32 a) }
let convBool (v : V) = fragment { let b = v.tc.X > 0.5f in let c = b && v.tc.Y > 0.2f || not b in return V4f(if c then 1.0f else 0.0f) }
let vecCmp (v : V) = fragment { if Vec.anySmaller v.tc (V2f(0.5f)) || Vec.allGreater v.tc V2f.Zero then return V4f.IIII else return V4f.OOOO }
let matchInt (v : V) = fragment {
    let k = int (v.tc.X * 4.0f)
    let c = match k with | 0 -> V3f.IOO | 1 -> V3f.OIO | 2 | 3 -> V3f.OOI | _ -> V3f.III
    return V4f(c, 1.0f) }

type S = { a : V3f; b : float32; c : int }
[<ReflectedDefinition>]
let mk (x : float32) = { a = V3f(x); b = x; c = 1 }
[<ReflectedDefinition>]
let bump (s : ref<float32>) = s.Value <- s.Value + 1.0f
let structRet (v : V) = fragment { let s = mk v.tc.X in let mutable t = V2f(s.b, 0.0f) in return V4f(s.a, s.b + float32 s.c) }

[<ReflectedDefinition>]
let sideEffect (dst : int[]) (i : int) = dst.[i] <- 1; 5
let cCond (dst : int[]) (src : int[]) = compute {
    let id = getGlobalId().X
    let r = if src.[id] > 0 then sideEffect dst id else 0
    dst.[id + 1] <- r }
type P = { pos : V3f; mass : float32; vel : V3f; id : int }
let cStruct (ps : P[]) (dt : float32) (n : int) = compute {
    let id = getGlobalId().X
    if id < n then
        let p = ps.[id]
        ps.[id] <- { p with pos = p.pos + p.vel * dt } }
let cPreInc (dst : int[]) = compute {
    let id = getGlobalId()
    let mutable k = 0
    for i in 0 .. id.X do
      for j in id.Y .. -1 .. 0 do
        k <- k + i * j
    dst.[id.X] <- k + getLocalId().Y + getWorkGroupId().Z + getWorkGroupCount().X }

let private fx (v : Effect) (f : Effect) =
    Setup.Run()
    let shader = WGSL.compileWithOutputs [ "Colors", typeof<V4f> ] [ v; f ]
    WGSL.shouldBeValid shader
    shader

let private frag (s : V -> Expr<'a>) = fx (Effect.ofFunction vs) (Effect.ofFunction s)

let private comp (size : V3i) (s : 'a) =
    Setup.Run()
    let shader = WGSL.compileCompute (ComputeShader.ofFunction size s)
    WGSL.shouldBeValid shader
    shader

[<Test>]
let ``Vector equality``() =
    frag vecEq |> ignore
    frag vecNeq |> ignore
    frag vecCmp |> ignore

[<Test>]
let ``Shift by a variable amount``() = frag shiftVar |> ignore

[<Test>]
let ``Texture size and level count``() = frag texSize |> ignore

[<Test>]
let ``Explicit LOD sampling in the vertex stage``() =
    fx (Effect.ofFunction texVs) (Effect.ofFunction vecCmp) |> ignore

[<Test>]
let ``Implicit LOD sampling in the vertex stage``() =
    let shader = fx (Effect.ofFunction texVsImplicit) (Effect.ofFunction vecCmp)
    shader.code |> should haveSubstring "textureSampleLevel"

[<Test>]
let ``Sampling in non-uniform control flow``() = frag texInIf |> ignore

[<Test>]
let ``Texture fetch, offset, bias and gather``() =
    frag texFetch |> ignore
    frag texOffset |> ignore
    frag texBias |> ignore
    frag texGather |> ignore

[<Test>]
let ``Shadow sampling``() =
    let shader = frag shadowS
    shader.code |> should haveSubstring "textureSampleCompare"
    shader.code |> should haveSubstring "sampler_comparison"

[<Test>]
let ``Swizzle write``() = frag swizzleWrite |> ignore

[<Test>]
let ``Matrices``() =
    frag m34 |> ignore
    frag m33 |> ignore
    frag m33rows |> ignore
    frag mInv |> ignore
    frag m44to33 |> ignore

[<Test>]
let ``Scalar arguments of vector builtins``() =
    frag clampVec |> ignore
    frag saturateVec |> ignore
    frag powVec |> ignore
    frag powVec2 |> ignore
    frag lerpVec |> ignore
    frag minVec |> ignore

[<Test>]
let ``Modulo, sign and abs``() =
    frag fmod |> ignore
    frag sgn |> ignore

[<Test>]
let ``Infinity and NaN``() =
    frag infLit |> ignore
    frag nanCheck |> ignore

[<Test>]
let ``Bool uniform``() = frag boolUniform |> ignore

[<Test>]
let ``Uniform without a scope``() = frag noScope |> ignore

[<Test>]
let ``Locals named like the entry point variables``() = frag localNamedOutput |> ignore

[<Test>]
let ``Control flow and conversions``() =
    frag whileLoop |> ignore
    frag uintOps |> ignore
    frag convBool |> ignore
    frag matchInt |> ignore
    frag structRet |> ignore

[<Test>]
let ``Storage buffer in a fragment shader``() = frag ssboFrag |> ignore

[<Test>]
let ``Integer varyings are flat``() =
    let shader = fx (Effect.ofFunction vsIdx) (Effect.ofFunction fsIdx)
    shader.code |> should haveSubstring "@interpolate(flat"

[<Test>]
let ``Interpolation modes are kept``() =
    let shader = fx (Effect.ofFunction vsFlat) (Effect.ofFunction fsFlat)
    shader.code |> should haveSubstring "@interpolate(flat"

[<Test>]
let ``Varying locations match when the vertex shader writes PointSize``() =
    fx (Effect.ofFunction vsPS) (Effect.ofFunction fsFC) |> ignore

[<Test>]
let ``Depth output``() =
    let shader = frag fsDepth
    shader.code |> should haveSubstring "@builtin(frag_depth)"

[<Test>]
let ``Conditional with a call is not turned into select``() =
    let shader = comp (V3i 64) cCond
    shader.code |> should not' (haveSubstring "select(")

[<Test>]
let ``Struct storage buffer``() = comp (V3i 64) cStruct |> ignore

[<Test>]
let ``Nested loops and compute builtins``() = comp (V3i(8, 8, 1)) cPreInc |> ignore

[<WGSLIntrinsic("fract({0})")>]
let fractional (x : float32) : float32 = onlyInShaderCode "fractional"

[<Test>]
let ``WGSLIntrinsic attribute``() =
    let shader = frag <| fun (v : V) -> fragment { return V4f(fractional v.tc.X) }
    shader.code |> should haveSubstring "fract("
