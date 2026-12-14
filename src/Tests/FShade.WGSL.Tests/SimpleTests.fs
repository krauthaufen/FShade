module SingleEffects

open System
open System.Text.RegularExpressions
open Aardvark.Base
open FShade
open NUnit.Framework
open FsUnit
open FShade.Tests

type Enum16ui =
    | A = 1234us
    | B = 4321us

type Enum32i =
    | C = 43
    | D = -22

type Vertex =
    {
        [<Position>] pos : V4f
        [<Color>] c : V4f
        [<Interpolation(InterpolationMode.NoPerspective ||| InterpolationMode.Sample)>] hugo : V3f
        [<Interpolation(InterpolationMode.Flat ||| InterpolationMode.PerPatch)>] hugo2 : V3f
        foo : V4f
        what : V4i
        [<Semantic("Id")>] id : int
        [<PrimitiveId>] primId : int
        [<Semantic("uid")>] uid : uint
        enum16ui : Enum16ui
        enum32i  : Enum32i
    }

type F32Vertex =
    {
        [<Color>] c : V4f
        whatever : float32
    }

type IntVertex =
    {
        [<Color>] c : int
    }

[<ReflectedDefinition>]
let assertT<'T> (v : 'T) = v

[<Test>]
let ``Reserved Names``() =
    Setup.Run()

    let shader (v : Vertex) =
        vertex {
            let mutable input = v.pos
            input <- V4f.Zero

            let mutable output = input
            output <- V4f.Zero

            let mutable this = output
            this <- V4f.Zero

            let mutable union = this
            union <- V4f.Zero

            let mutable sample = union
            sample <- V4f.Zero

            let mutable foo' = sample
            foo' <- V4f.Zero

            return foo'
        }

    WGSL.shouldCompile [Effect.ofFunction shader]


let shaderConstantNormalized (v : Vertex) =
    vertex {
        let a = V4f(1.0f,2.0f,3.0f,4.1f).Normalized
        let b = V3f(-1.0f, 1.0f, 1.4142f) |> Vec.normalize
        return { v with pos = a * b.XYZI * v.pos }
    }
    
[<Test>]
let ``[OfFunction] Normalize a constant``() =
    Setup.Run()
    let e = Effect.ofFunction shaderConstantNormalized
    WGSL.shouldBeUnsupported [e]
    


[<Test>]
let ``Simple fragment shader``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            return v.c
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]


[<Test>]
let ``Helper with duplicate names``() =
    Setup.Run()

    let vert (v : Vertex) =
        vertex {
            if v.pos.X > 0.0f then
                let Positions = v.pos.W + v.pos.X
                let (a,b) =
                    let v = 2.0f * v.pos
                    (v.X, v.Y + 1.0f + Positions)
                return { v with pos = V4f(a,b,b,a) }
            else
                return { v with pos = V4f.Zero }
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction vert ]


type PointSizeVertex =
    {
        [<Position>] pos : V4f
        [<Color>] c : V4f
        [<PointSize>] s : float32
    }


[<Test>]
let ``PointSize shader``() =
    Setup.Run()

    let vert (v : PointSizeVertex) =
        vertex {
            if v.pos.X > 0.0f then
                let Positions = v.pos.W + v.pos.X
                let (a,b) =
                    let v = 2.0f * v.pos
                    (v.X, v.Y + 1.0f + Positions)
                return { v with pos = V4f(a,b,b,a); s = 10.0f }
            else
                return { v with pos = V4f.Zero; s = 5.0f }
        }

    WGSL.shouldCompile [ Effect.ofFunction vert ]




[<ReflectedDefinition>]
let fillArray (array : Arr<N<10>, V4f> ref) denom =
    for i in 0 .. 9 do
        array.Value.[i] <- V4f(float32 i / denom)


[<Test>]
let ``Fill Array with Function``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let array = Arr<N<10>, V4f>()

            10.0f |> fillArray &&array

            return array.[uniform?color]
        }

    let expectedFillArrayGLSL =
        [
            "void .*_fillArray_.*\(inout vec4 array\[10], float denom\)"
            "{"
            "    for\(int i = 0; \(i < 10\); i\+\+\)"
            "    {"
            "        array\[i] = vec4\(\(float\(i\) \/ denom\)\);"
            "    }"
            "}"
        ]
        |> String.concat "\\s*"

    let expectedMainGLSL =
        [
            "vec4 array\[10\];"
            ".*_fillArray_.*\(array, 10\.0\);"
            "ColorsOut = array\[color\]"
        ]
        |> String.concat "\\s*"

    WGSL.shouldCompile [ Effect.ofFunction frag ]


[<ReflectedDefinition>]
let fillArrayReturn (array : Arr<N<10>, V4f>) denom =
    for i in 0 .. 9 do
        array.[i] <- V4f(float32 i / denom)

    array


[<Test>]
let ``Fill Array with Return Function``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let array = Arr<N<10>, V4f>()


            let array1 = fillArrayReturn array 10.0f

            return array1.[uniform?color]
        }

    let expectedFillArrayGLSL =
        [
            "vec4\[10\] .*_fillArrayReturn_.*\(vec4 array\[10], float denom\)"
            "{"
            "    for\(int i = 0; \(i < 10\); i\+\+\)"
            "    {"
            "        array\[i] = vec4\(\(float\(i\) \/ denom\)\);"
            "    }"
            "    return array;"
            "}"
        ]
        |> String.concat "\\s*"

    let expectedMainGLSL =
        [
            "vec4 array\[10\];"
            "vec4 array1\[10\] = .*_fillArrayReturn_.*\(array, 10\.0\);"
            "ColorsOut = array1\[color\]"
        ]
        |> String.concat "\\s*"


    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<ReflectedDefinition>][<Inline>]
let fillArrayInline (array : Arr<N<10>, V4f>) denom =
    for i in 0 .. 9 do
        array.[i] <- V4f(float32 i / denom)


[<Test>]
let ``Fill Array with Inline Function``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let array = Arr<N<10>, V4f>()

            10.0f |> fillArrayInline array

            // using this instead works
            // fillArrayInline array 10.0

            return array.[uniform?color]
        }

    let expectedGLSL =
        [
            "vec4 array\[10];"
            "for\(int i = 0; \(i < 10\); i\+\+\)"
            "{"
            "    array\[i\] = vec4\(\(float\(i\) \/ 10\.0\)\);"
            "}"
            "ColorsOut = array\[color\];"
        ]
        |> String.concat "\\s*"

    WGSL.shouldCompile [ Effect.ofFunction frag ]



[<ReflectedDefinition>][<Inline>]
let valueIdentity v = v

[<ReflectedDefinition>][<Inline>]
let condTimesTwo (v : float32) =
    if v > 0.5f then
        valueIdentity (v * 2.0f)
    else
        valueIdentity v

[<Test>]
let ``Nested Double Inline``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {

            let v = condTimesTwo (uniform?value)

            return V4f(v)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<ReflectedDefinition;AutoOpen>]
module Helper =
    let b (h : float32) (s : float32) (v : float32) =
        let s = clamp 0.0f 1.0f s
        let v = clamp 0.0f uniform?Blubb?MaxValue v

        let h = h % 1.0f
        let h = if h < 0.0f then h + 1.0f else h
        let hi = floor ( h * 6.0f ) |> int
        let f = h * 6.0f - float32 hi
        let p = v * (1.0f - s)
        let q = v * (1.0f - s * f)
        let t = v * (1.0f - s * ( 1.0f - f ))
        match hi with
            | 1 -> V3f(q,v,p)
            | 2 -> V3f(p,v,t)
            | 3 -> V3f(p,q,v)
            | 4 -> V3f(t,p,v)
            | 5 -> V3f(v,p,q)
            | _ -> V3f(v,t,p)

    let a (h : float32) (s : float32) (v : float32) =
        if h < 0.0f then discard()
        b h s v

    let hsv2rgb (h : float32) (s : float32) (v : float32)  =
        a h s v

    type UniformScope with
        member x.RegionBuffer : array<int> = uniform?StorageBuffer?RegionBuffer

    let sampleOffsets16 =
        [|
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
            V3f(0.0,0.0,0.0)
        |]

[<ReflectedDefinition>]
let util (a : ref<float32>) =
    a := !a + 1.0f

[<ReflectedDefinition>]
let util2 (a : ref<float32>) =
    a.Value <- a.Value + 1.0f

[<Test>]
let ``Ref translated to inout``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let a = ref v.pos.X
            util a
            util2 a
            return !a * v.c
        }

    let rx name =
        String.concat "" [
            "[ \t\r\n]*void[ \t]+(.*?)_" + name + "_(.*?)\(inout[ \t]+float[ \t]+a\)"
            "[ \t\r\n]*\{"
            "[ \t\r\n]*a[ \t]+\=[ \t]+\(a[ \t]+\+[ \t]+1\.0\);"
            "[ \t\r\n]*\}"
        ]

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<ReflectedDefinition>]
let util3 (a: ref<float32>) (b: ref<float32>) =
    1.0f + !a + !b

[<Test>]
let ``Address-of with function call``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            let a = assertT v.c.X
            let b = 0.0f
            return util3 &&a &&b
        }

    WGSL.shouldCompile [ Effect.ofFunction fs ]

type UniformScope with
    member x.Test : int[] = uniform?StorageBuffer?Test

type UniformScope with
    member x.Count : int = uniform?Count
    member x.Trafo : M34f = uniform?Hugo

type MyVertex =
    {
        [<Position>] pos : V4f
        [<Color>] c : V4f
        [<Semantic("AAATrafo")>] trafo : M34f
    }
    
type MyVertex2 =
    {
        [<Position>] pos : V4f
        [<Color>] c : V4f
    }

[<Test>]
let ``Compose variables correct``() =
    let frag (v : MyVertex) =
        fragment {
            let a = v.trafo * v.pos
            let mutable value = a.X
            for i in 0 .. uniform.Count do
                value <- sin(float32 i) * cos(float32 i) * value
            return (1.0f + value) * v.c
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction frag; Effect.ofFunction frag]


[<ReflectedDefinition>]
let clampPointToPolygon (vc : int) (p : V3f) =

    if vc > 0 then
        (p, vc, -1, -1)
    else
        (p * 2.0f, vc + 1, -1, -1)

[<Test>]
let ``Struct declaration`` () =
    Setup.Run()

    let frag1 (v : Vertex) =
        fragment {

            let (x, y, z, w) = clampPointToPolygon ((int)v.pos.X) (v.pos.XYZ)
            return V4f(x, float32 (y + z + w))
        }

    WGSL.shouldCompile [ Effect.ofFunction frag1 ]

    let frag2 (v : Vertex) =
        fragment {

            let (x, y, _, _) = clampPointToPolygon ((int)v.pos.X) (v.pos.XYZ)
            return V4f(x, float32 y)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag2 ]

    let frag3 (v : Vertex) =
        fragment {

            let (x, _, _, _) = clampPointToPolygon ((int)v.pos.X) (v.pos.XYZ)
            return V4f(x, 1.0f)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag3 ]


type UniformScope with
    member x.SomeUniform : V3f = uniform?SomeUniform
    member x.SomeUniformArr : Arr<N<3>,V3f> = uniform?SomeUniformArr


[<ReflectedDefinition>] [<Inline>]
let inlineFun1 (forward : V3f) (up : V3f) =
    Vec.Cross(up, -forward) + up - forward


[<ReflectedDefinition>] [<Inline>]
let inlineFun2 (p : V3f) =

    let i = int p.X

    let n = Vec.dot p uniform.SomeUniformArr.[i]

    let irr = inlineFun1 uniform.SomeUniformArr.[i] (uniform.SomeUniform * n)

    irr * p.Z


[<Test>]
let ``Inline Inline`` () =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let x = inlineFun2 (v.pos.XYZ)
            return V4f(x.X, x.Y, x.Z, 1.0f)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

let private textureArraySampler =
    sampler2d {
        textureArray uniform?TextureArray 12
        filter Filter.MinMagLinear
        addressU WrapMode.Clamp
        addressV WrapMode.Clamp
    }

[<ReflectedDefinition>] [<Inline>]
let GetSample(switch : int, lc : V2f, sam : Sampler2d) : V3f =
    match switch with
    | 1 -> sam.Sample(lc).XYZ
    | 2 -> sam.Sample(lc * 2.0f).XYZ
    | _ -> V3f.OOO

[<Test>]
let ``Sampler Loop Inline`` () =
    Setup.Run()

    let frag (switch : int) (v : Vertex) =
        fragment {
            let lc = v.pos.XY
            let mutable sum = V3f.Zero
            for i in 0..uniform?TextureCount-1 do
                let layer = GetSample(switch, lc, textureArraySampler.[i])
                sum <- sum + layer

            return V4f(sum, 1.0f)
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction (frag 1) ]

type Fragment =
    {
        [<Color>] c : V4f
        [<Depth(DepthWriteMode.OnlyLess)>] d : float32
    }

type DepthFragment =
    {
        [<Depth(DepthWriteMode.OnlyLess)>] d : float32
    }

[<ReflectedDefinition>]
let makeFragment d =
    {
        c = V4f.IIII
        d = d
    }

[<ReflectedDefinition>]
let makeDepthFragment d =
    {
        d = d
    }

[<Test>]
let ``Depth Only Less``() =
    Setup.Run()

    let fs1 (v : Vertex) =
        fragment {
            return {
                c = V4f.IIII
                d = 0.5f
            }
        }

    let fs2 (v : Vertex) =
        fragment {
            return makeFragment v.pos.Z
        }

    let fs3 (v : Vertex) =
        fragment {
            return makeDepthFragment v.pos.Z
        }

    let expected = "layout\(depth_less\) out float gl_FragDepth;"
    WGSL.shouldCompile [ Effect.ofFunction fs1 ]
    WGSL.shouldCompile [ Effect.ofFunction fs2 ]
    WGSL.shouldCompile [ Effect.ofFunction fs3 ]

[<ReflectedDefinition>] [<Inline>]
let createTuple(x : V3f) : (Arr<N<5>,V3f> * int) =
    let arr = Arr<N<5>, V3f>()
    let mutable cnt = 0
    for i in 0..4 do
        if x.Length < float32 i * 0.4f then
            arr.[cnt] <- x
            cnt <- cnt + 1

    (arr, cnt)

[<Test>]
let ``Tuple Inline`` () =
    Setup.Run()

    let frag (v : Vertex) =

        fragment {

            let (va, vc) = createTuple v.pos.XYZ

            let mutable col = V3f.OOO
            for i in 0..vc-1 do
                col <- col + (va.[i]) * (float32 i)

            return V4f(col, 1.0f)
        }

    WGSL.shouldCompile [ Effect.ofFunction (frag) ]

[<ReflectedDefinition>] [<Inline>]
let computeSome va vb vc =
    let e1 = vb - va
    let e2 = vc - va
    Vec.cross e1 e2 |> Vec.length


[<Test>]
let ``Variable Declaration`` () =
    Setup.Run()

    let frag (v : Vertex) =

        fragment {

            let va = Unchecked.defaultof<Arr<N<5>,V3f>>

            let tmp = v.pos * 2.0f
            let mutable value = 0.0f
            for i in 0..3 do
                let v = if v.pos.W > 0.0f then 1.0f else computeSome tmp.XYZ va.[i] va.[i+1]
                value <- value + v

            return V4f(value)
        }

    WGSL.shouldCompile [ Effect.ofFunction (frag) ]

type VertexClip =
    {
        [<Position>] pos : V4f
        [<Color>] c : V4f
        [<ClipDistance>] cd : float32[]
    }

[<Test>]
[<Ignore("Needs to be fixed.")>]
let ``ClipDistance Pass-Through`` () =
    Setup.Run()

    let vs (v : Vertex) =
        vertex {

            let plane : V4f = uniform?ClipPlane
            let cd = Vec.dot v.pos plane

            return { pos = v.pos; c = v.c ; cd = [| cd |] }
        }

    let gs (t : Triangle<VertexClip>) =

        triangle {
            yield t.P0
            yield t.P1
            yield t.P2
        }

    let frag (v : Vertex) =

        fragment {
            return V4f(1, 1, 1, 1)
        }

    WGSL.shouldCompile [ Effect.ofFunction vs; Effect.ofFunction gs; Effect.ofFunction frag ]

[<Test>]
let ``ClipDistance composition`` () =
    Setup.Run()

    let vs1 (v : VertexClip) =
        vertex {
            let plane : V4f = uniform?ClipPlane
            let cd = Vec.dot v.pos plane
            if plane.X > 0.0f then
                return { pos = v.pos; c = v.c ; cd = [| cd |] }
            else
                return { pos = v.pos; c = v.c ; cd = [| cd; cd |] }
        }

    let vs2 (v : VertexClip) =
        vertex {
            return { v with pos = v.pos * 0.5f }
        }

    WGSL.shouldBeUnsupported [
        Effect.ofFunction vs1
        Effect.ofFunction vs2
    ]

type VertexWithPid =
    {
        [<Position>] pos : V4f
        [<PrimitiveId>] pid : uint32
    }

[<Test>]
let ``GS PrimitiveId`` () =
    Setup.Run()

    let gs (t : Triangle<VertexWithPid>) =

        triangle {
            let pid = t.P0.pid
            if pid &&& 1u = 0u then
                yield t.P0
                yield t.P1
                yield t.P2
        }

    let frag (v : Vertex) =

        fragment {
            return V4f(1, 1, 1, 1)
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction gs; Effect.ofFunction frag ]

type VertexLayer =
    {
        [<Position>] pos : V4f
        [<Layer>] l : int
    }

[<Test>]
let ``GS Composition with Layer`` () =
    Setup.Run()

    let gs1 (t : Triangle<VertexLayer>) =

        triangle {
            let layer = int t.P0.pos.X
            yield { t.P0 with l = layer }
            yield { t.P1 with l = layer }
            yield { t.P2 with l = layer }
        }

    let gs2 (t : Triangle<VertexLayer>) =

        triangle {
            yield t.P0
            yield t.P1
            yield t.P2

            restartStrip()

            yield t.P0
            yield t.P2
            yield t.P1
        }

    let frag (v : Vertex) =

        fragment {
            return V4f(1, 1, 1, 1)
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction gs1; Effect.ofFunction gs2; Effect.ofFunction frag ]

type VertexLayerSid =
    {
        [<Position>] pos : V4f
        [<Layer>] l : int
        [<SourceVertexIndex>] sid : int
    }

[<Test>]
let ``GS Composition with Layer2`` () =
    Setup.Run()

    let gs1 (t : Triangle<VertexLayerSid>) =

        triangle {
            let layer = int t.P0.pos.X
            yield { t.P0 with l = layer; sid = 0 }
            yield { t.P1 with l = layer; sid = 1 }
            yield { t.P2 with l = layer; sid = 2 }
        }

    let gs2 (t : Triangle<Vertex>) =

        triangle {
            if t.P0.pos.X > 1.0f then
                yield t.P0
                yield t.P1
                yield t.P2
        }

    let frag (v : Vertex) =

        fragment {
            return V4f(1, 1, 1, 1)
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction gs1; Effect.ofFunction gs2; Effect.ofFunction frag ]


let sampler1 =
    sampler2d {
        texture uniform?Texture
    }

let sampler2 =
    sampler2d {
        texture uniform?Texture
    }

let sampler3 =
    sampler2d {
        texture uniform?OtherTexture
    }

[<Test>]
let ``DuplicateId`` () =
    Setup.Run()

    let psOther (v : Vertex) =
        fragment {
            let value = sampler3.Sample(v.pos.XY).X
            return V4f(value, 1.0f, 1.0f, 1.0f)
        }

    let fxOther = Effect.ofFunction psOther

    let ps1 (v : Vertex) =
        fragment {
            let value = sampler1.Sample(v.pos.XY).X
            return V4f(value, 1.0f, 1.0f, 1.0f)
        }

    let fx1 = Effect.ofFunction ps1

    // different texture name and sampler name -> passes
    if fxOther.Id = fx1.Id then
        failwith "FAIL"

    let ps2 (v : Vertex) =
        fragment {
            let value = sampler2.Sample(v.pos.XY).X
            return V4f(value, 1.0f, 1.0f, 1.0f)
        }

    let fx2 = Effect.ofFunction ps2

    // same texture name, but different sampler name -> will have same Id
    if fx1.Id = fx2.Id then
        failwith "duplicate id"


[<ReflectedDefinition>]
let helper (v : V4f) =
    // without this uniform query (e.g. replacing it by a constant) the helper will be generated in the global block
    match uniform?CRASH with
    | 1 -> v * 2.0f
    | _ -> v

[<Test>]
let ``VS/TS shared helper`` () =
    Setup.Run()

    let vs(v : Vertex) =
        vertex {
            let pp = helper v.pos
            return { v with pos = pp }
        }

    let ts (t : Patch<3 N, Vertex>) =

        tessellation {

            let! coord = tessellateTriangle 2.0f (2.0f, 2.0f, 2.0f)

            let v = t.[0].pos * coord.X + t.[1].pos * coord.Y + t.[2].pos * coord.Z

            let pp = helper v

            return { t.[0] with pos = pp }
        }

    let frag (v : Vertex) =
        fragment {
            return V4f(1, 1, 1, 1)
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction vs; Effect.ofFunction ts; Effect.ofFunction frag ]

module ReflectedFunctionTest = 

    let constantArray =
        [| V4f.Zero |]

    [<ReflectedDefinition>]
    let foo () =
        V3f.Zero

    [<ReflectedDefinition>]
    let get (tc : float32) =
        constantArray.[int tc]

[<Test>]
let ``Reflected function``() =
    Setup.Run()

    let vs (v : Vertex) =
        vertex {
            return ReflectedFunctionTest.foo()
        }

    let fs (v : Vertex) =
        fragment {
            return V4f(ReflectedFunctionTest.foo(), 1.0f)
        }

    WGSL.shouldCompile [Effect.ofFunction vs; Effect.ofFunction fs]

[<Test>]
let ``Reflected function with constant array``() =
    Setup.Run()

    let function0 (v : MyVertex2) =
         vertex {
            let h = ReflectedFunctionTest.get (float32 ((v.pos.X**0.15f)*0.8f))
            return { v with c = h }
         }

    let function1 (v : MyVertex2) =
        vertex { 
            let h = ReflectedFunctionTest.get (float32 v.pos.Y / 6.0f)
            return { v with pos = h }
        }

    let function2 (v : MyVertex2) =
        fragment {
            let h = ReflectedFunctionTest.get (v.pos.X / 8.0f)
            return { v with pos = h }
        }

    WGSL.shouldCompile [
        Effect.ofFunction function0
        Effect.ofFunction function1
        Effect.ofFunction function2
    ]

[<Test>]
let ``Multiple interpolation qualifiers``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return v.hugo + v.hugo2
        }

    WGSL.shouldCompile [Effect.ofFunction fs]

[<Test>]
let ``Integer with implicit flat interpolation``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return V3f v.what
        }

    WGSL.shouldCompile [Effect.ofFunction fs]

[<Test>]
let ``Integer with implicit flat interpolation 2``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            let _ = v.what
            let _ = v.uid
            return v.c
        }

    WGSL.shouldCompile [Effect.ofFunction fs]

[<Test>]
let ``Integer fragment output``() =
    Setup.Run()

    let fs (v : IntVertex) =
        fragment {
            return V2i(v.c + 1, 0)
        }

    let fs2 (v : IntVertex) =
        fragment {
            return v.c + 2
        }

    WGSL.shouldCompile [Effect.ofFunction fs; Effect.ofFunction fs2]

[<Test>]
let ``Integer vertex field output``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return { v with c = v.c + 1.0f }
        }

    let fs2 (v : Vertex) =
        fragment {
            return { v with id = int v.id; uid = uint v.id}
        }

    WGSL.shouldBeUnsupported [Effect.ofFunction fs; Effect.ofFunction fs2]

[<Test>]
let ``Output type conversions``() =
    Setup.Run()

    let fs1 (v : Vertex) =
        fragment {
            return v.c + 1.0f
        }

    let fs2 (v : Vertex) =
        fragment {
            return v.c.ZXY + 2.0f
        }

    let fs3 (v : Vertex) =
        fragment {
            return v.c.WX + 3.0f
        }

    WGSL.shouldCompile [
        Effect.ofFunction fs1
        Effect.ofFunction fs2
        Effect.ofFunction fs3
    ]

[<Test>]
let ``Primitive id``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return v3ui <| V4i(v.primId)
        }

    WGSL.shouldBeUnsupported [
        Effect.ofFunction fs
    ]

[<Test>]
let ``UInt32 literals``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return V3ui(0xFFFFFFFFu)
        }

    WGSL.shouldCompile [ Effect.ofFunction fs ]

[<Test>]
let ``Float32 vertex types``() =
    Setup.Run()

    let fs1 (v : F32Vertex) =
        fragment {
            return v.c + V4f.XAxis
        }

    let fs2 (v : Vertex) =
        fragment {
            return v.c.YXZW + (V4f.YAxis * 2.0f)
        }

    let fs3 (v : F32Vertex) =
        fragment {
            return {| whatever = float32 (v.c.XYZ + 2.0f).Y |}
        }

    let fs4 (v : F32Vertex) =
        fragment {
            return v.whatever - 1.0f
        }

    let expected =
        [
            "float whateverC = float((((fs_Colors + vec4(1.0, 0.0, 0.0, 0.0)).yxzw + vec4(0.0, 2.0, 0.0, 0.0)).xyz + 2.0).y);"
            "whateverOut = whateverC;"
            "ColorsOut = (whateverC - 1.0);"
        ]
        |> List.map Regex.Escape

    WGSL.shouldCompile [
        Effect.ofFunction fs1
        Effect.ofFunction fs2
        Effect.ofFunction fs3
        Effect.ofFunction fs4
    ]

[<Test>]
let ``Enum with non-int32 underlying type``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            if v.enum16ui.HasFlag (v.enum16ui ^^^ Enum16ui.B) then
                return V2ui(uint32 v.enum16ui, uint32 Enum16ui.A)
            else
                return V2ui.Zero
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction fs ]

[<Test>]
let ``Enum integer conversions``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            let _ = assertT <| uint32 v.enum32i
            let _ = assertT <| uint32 Enum16ui.B

            let _ = assertT <| LanguagePrimitives.EnumToValue v.enum32i
            let _ : Enum32i = assertT <| LanguagePrimitives.EnumOfValue v.id
            let _ = assertT <| enum<Enum32i> v.id

            let _ = assertT <| LanguagePrimitives.EnumToValue v.enum16ui
            let _ : Enum16ui = assertT <| LanguagePrimitives.EnumOfValue (uint16 v.id)

            return 0
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction fs ]

type UniformScope with
    member x.SomeVector : V3f = x?Foo?Bar?MyVector
    member x.SomeVector2 : V3f = x?Foo?Bar?MyVector
    member x.BadVector : float32 = x?Foo?Bar?MyVector
    member x.BadVector2 : V3f = x?MyBuff?Yea?MyVector
    member x.MyPushedVec : V3f = x?PushConstant?Vec
    member x.MyPushedVal : float32 = x?PushConstant?Val

[<Test>]
let ``Uniform alias``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return uniform.SomeVector + uniform.SomeVector2
        }

    WGSL.shouldCompile [ Effect.ofFunction fs ]

[<Test>]
let ``Uniform alias with mismatching type``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return uniform.SomeVector + V3f(uniform.BadVector, 0.0f, 0.0f)
        }

    let exn =
        Assert.Throws(fun () ->
            let e = Effect.ofFunction fs
            e.Shaders |> ignore
        )

    Assert.That(exn.Message, Does.Contain "has conflicting types")

[<Test>]
let ``Uniform alias with mismatching scope``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return uniform.SomeVector + uniform.BadVector2
        }

    let exn =
        Assert.Throws(fun () ->
            let e = Effect.ofFunction fs
            e.Shaders |> ignore
        )

    Assert.That(exn.Message, Does.Contain "has conflicting values")

[<Test>]
let ``Uniform and storage buffers use std140 and std430 layout``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return uniform.RegionBuffer.[0]
        }

    let fsu (v : Vertex) =
        fragment {
            return uniform.SomeUniformArr.[0]
        }

    let cs (mybuffer : int[]) =
        compute {
            let id = getGlobalId().XY
            mybuffer.[id.X] <- id.Y
        }

    WGSL.shouldCompile [ Effect.ofFunction fs ]
    WGSL.shouldCompile [ Effect.ofFunction fsu ]
    WGSL.shouldCompileCompute (ComputeShader.ofFunction (V3i(128)) cs)

[<Test>]
let ``Push constants``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            return V4f(uniform.MyPushedVec, uniform.MyPushedVal)
        }

    WGSL.shouldCompile [ Effect.ofFunction fs ]

[<Test>]
let ``Tuple item access (fst, snd)``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            let r = v.c.X, v.c.Y * v.c.Z
            return fst r + snd r
        }

    WGSL.shouldCompile [ Effect.ofFunction fs ]


type TupleRecord =
    { st: float32 * float32 }

type UniformScope with
    member x.TupleArr : TupleRecord[] = x?StorageBuffer?TupleArr

[<ReflectedDefinition>]
let nestedTupleInput ((s, t) : float32 * float32) =
    pow s t

[<ReflectedDefinition>]
let tupleInput ((x, (y, z)) : float32 * (float32 * float32)) ((u, v) : float32 * float32) (st : float32 * float32) =
    x + y * y * z - u / v + nestedTupleInput st

[<Test>]
let ``Tuple function arguments``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            let xyz = v.c.X, (v.c.Y, v.c.Z)
            let uv = v.foo.X, v.foo.Y
            uniform.TupleArr.[0] <- { st = v.hugo.X, v.hugo.Y }
            let r = uniform.TupleArr.[1]
            return tupleInput xyz uv r.st
        }

    WGSL.shouldCompile [ Effect.ofFunction fs ]

let boundedSampler1 =
    sampler2d {
        textureArray uniform?Texture1 512
    }

let unboundedSampler2 =
    sampler2d {
        textureArray uniform?Texture2 -1
    }

let unboundedSampler3 =
    sampler2d {
        textureArray uniform?Texture3 -1
    }

[<Test>]
let ``Unbounded sampler arrays``() =
     Setup.Run()

     let fs (v : Vertex) =
         fragment {
             let p1 = boundedSampler1.[uniform.Test.[v.id]].Sample v.foo.XY
             let p2 = unboundedSampler2.[uniform.Test.[v.id]].Sample v.foo.XY
             let p3 = unboundedSampler3.[uniform.Test.[v.id]].Sample v.foo.XY
             return p1 + p2 + p3 + uniform.SomeUniformArr.[v.id].X
         }

     // All descriptors in Vulkan take up exactly one slot (even sampler arrays).
     // Unbounded sampler arrays must be the last binding in the set.
     // If there are multiple unbounded arrays, they are put into separate sets.
     WGSL.shouldBeUnsupported [ Effect.ofFunction fs ]

[<Test>]
let ``Special floating-point constants``() =
    Setup.Run()

    let fs (v : Vertex) =
        fragment {
            let _ = nanf
            let _ = nan
            let _ = infinityf
            let _ = infinity
            let _ = -infinityf
            let _ = -infinity
            return v.c
        }

    WGSL.shouldCompile [ Effect.ofFunction fs ]

[<ReflectedDefinition>]
let inc (x: int ref) =
    x.Value <- x.Value + 1

[<ReflectedDefinition>]
let weirdInc () (_: unit) (x: int ref) () =
    inc x

[<Test>]
let ``Function with unit arguments``() =
    Setup.Run()

    let frag (v: Vertex) =
        fragment {
            let value = v.id
            weirdInc () (inc &&value) &&value ()
            return value
        }

    let expected =
        [
            "int value = fs_Id;"
            ".+_inc_.+\(value\);"
            ".+_weirdInc_.+\(value\);"
            "ColorsOut = value;"
        ]
        |> String.concat "\\s*"

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<ReflectedDefinition>]
let incAndRet (x: int ref) =
    x.Value <- x.Value + 1
    x.Value

[<ReflectedDefinition>]
let return2ndArg x y z =
    y

type UniformScope with
    member _.V3iArr : V3i[] = uniform?StorageBuffer?V3iArr

[<Test>]
let ``Dead-code elimination of utility functions``() =
    Setup.Run()

    let frag (v: Vertex) =
        fragment {
            let a = v.id
            return2ndArg (incAndRet &&uniform.V3iArr.[v.id].X) v.what.Y (incAndRet &&a) |> ignore
            let b = return2ndArg (incAndRet &&uniform.V3iArr.[v.id].X) v.what.X (incAndRet &&a)
            return a + b
        }

    let expected =
        [
            "int a = fs_Id;"
            ".+_incAndRet_.+\(V3iArr\[fs_Id\]\.x\);"
            ".+_incAndRet_.+\(a\);"
            ".+_incAndRet_.+\(V3iArr\[fs_Id\]\.x\);"
            ".+_incAndRet_.+\(a\);"
            "int b = .+_return2ndArg_.+\(fs_what\.x\);"
            "ColorsOut = \(a \+ b\);"
        ]
        |> String.concat "\\s*"

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<KeepCall; ReflectedDefinition>]
let id x = x

[<Test>]
let ``Simplify complex RHS expressions``() =
    Setup.Run()

    let frag (v: Vertex) =
        fragment {
            let mutable x = 0.0f
            x <-
                if v.what.X > 0 then
                    if v.id = 0 then
                        let a = id v.foo
                        a.X * a.Y
                    else
                        0.0f
                else
                    -1.0f

            let mutable y =
                if v.id = 0 then
                    let mutable value = V3f.Zero
                    value <- V3f.One
                    value.X + value.Y
                else
                   0.0f

            let mutable u = V3f.Zero
            u.X <-
                if v.id = 0 then
                    let a = id v.hugo2
                    a.X + a.Y
                else
                    0.0f

            uniform.V3iArr.[0] <-
                if v.id = 0 then
                    let a = id v.what
                    a.XYZ
                else
                    V3i.Zero

            return
                if v.id = 0 then
                    let a = id v.hugo
                    a.X * a.Z * u.X
                else
                    x * y
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Do not emit return statement for compute, geometry, raygen, and intersection shaders``() =
    Setup.Run()

    let gs (t : Triangle<Vertex>) =
        triangle {
            if t.P0.primId = 0 then
                yield t.P0
                yield t.P1
                yield t.P2
            let _ = uniform.Test.[t.P0.primId]
            ()
        }

    let cs (data: int[]) =
        compute {
            let _ = data.[getGlobalId().X]
            ()
        }

    let rgen (input: RayGenerationInput) =
        raygen {
            let _ = uniform.Test.[input.work.id.X]
            ()
        }

    let rint (_: RayIntersectionInput) =
        intersection {
            let _ = Intersection.Report(0.5f, RayHitKind.FrontFacingTriangle)
            ()
        }

    let rtx =
        let defaultHitGroup =
            hitgroup {
                intersection rint
            }

        raytracingEffect {
            raygen rgen
            hitgroup "Main" defaultHitGroup
        }

    WGSL.shouldBeUnsupported [ Effect.ofFunction gs ]
    WGSL.shouldCompileCompute (ComputeShader.ofFunction V3i.MaxValue cs)

type Frag1 =
    {
        [<Semantic("Color1")>] c1 : V4f
        [<Semantic("Color2")>] c2 : V4f
        [<FragCoord>] fc : V4f
    }

type Frag2 =
    {
        [<Semantic("Color1")>] c1 : V3f
        [<Semantic("Color3")>] c3 : V3f
        [<FragCoord>] fc : V4f
    }

[<Test>]
let ``Composition of fragment shaders with multiple returns`` () =
    Setup.Run()

    let fs0 (f: Frag1) = fragment { if f.fc.X > 0.0f then return { f with c1 = f.c1 * 1.01f; c2 = f.c2 + 1.01f; fc = f.fc * 2.0f } else return f }
    let fs1 (f: Frag1) = fragment { return { f with c1 = f.c1 * 0.5f } }
    let fs2 (f: Frag1) = fragment { return { f with c1 = f.c1 * 1.02f; c2 = f.c2 + f.c1 } }
    let fs3 (f: Frag2) = fragment { if f.fc.X > 0.1f then return { f with c1 = f.c1 * 1.03f; c3 = f.c3 + 1.03f } else return f }

    let effects = [
        Effect.ofFunction fs0
        Effect.ofFunction fs1
        Effect.ofFunction fs2
        Effect.ofFunction fs3
    ]

    let outputs = [
        "Color1", typeof<V3f>
        "Color2", typeof<V3f>
        "Color3", typeof<V3f>
    ]

    WGSL.compileWithOutputs outputs effects |> WGSL.shouldBeValid

[<Test>]
let ``Geometry shader with non-record yield expression`` () =
    Setup.Run()

    let normalLine (x : Point<Vertex>) =
        line {
            let v = x.Value
            yield v
            yield { v with pos = v.pos * 0.5f }
        }

    WGSL.shouldBeUnsupported [
        Effect.ofFunction normalLine
    ]