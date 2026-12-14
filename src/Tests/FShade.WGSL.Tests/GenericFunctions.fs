module GenericFunctions

// Inline functions with SRTP constraints are compiled from the reflected definition of their
// witness-passing variant: the witnesses of the call site are substituted, so each instantiation
// becomes an ordinary utility function (named after the type arguments) using the resolved operators.

open Aardvark.Base
open FShade
open FShade.Tests
open NUnit.Framework

type Vertex =
    {
        [<Position>] pos : V4f
        [<Color>] c : V4f
        [<Semantic("Normal")>] n : V3f
        [<Semantic("Id")>] id : int
    }

[<ReflectedDefinition>]
let inline genericAdd x y =
    x + y

[<ReflectedDefinition>]
let inline lerpGeneric a b t =
    a + (b - a) * t

[<ReflectedDefinition>]
let inline addTwice x y =
    genericAdd (genericAdd x y) y

[<ReflectedDefinition>]
let inline increment x =
    x + LanguagePrimitives.GenericOne

[<ReflectedDefinition>]
let inline sumArr (arr : Arr<N<4>, ^a>) =
    let mutable s = LanguagePrimitives.GenericZero
    for i in 0 .. 3 do
        s <- s + arr.[i]
    s

[<ReflectedDefinition>]
let inline maxOf a b =
    if a > b then a else b

[<ReflectedDefinition>]
let inline lengthOf (x : ^a) : float32 =
    (^a : (member Length : float32) x)

[<ReflectedDefinition>]
let inline toFloat x =
    float32 x

[<ReflectedDefinition>]
let inline squareRoot x =
    sqrt x

[<ReflectedDefinition; Inline>]
let inline scaleInline x s =
    x * s

[<ReflectedDefinition>]
let inline pick (flag : bool) a b =
    if flag then a + b else a - b

[<ReflectedDefinition>]
let addVectors (a : V3f) (b : V3f) =
    genericAdd a b

// generic functions without constraints (no witnesses involved)
[<ReflectedDefinition>]
let select (c : bool) (a : 'a) (b : 'a) =
    if c then a else b

type Pair<'a> =
    {
        first : 'a
        second : 'a
    }

[<ReflectedDefinition>]
let swap (p : Pair<'a>) =
    { first = p.second; second = p.first }

let private helper = @"[A-Za-z0-9_]+"

[<Test>]
let ``Generic add with vectors and scalars``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let x = genericAdd v.c.XYZ v.n
            let y = genericAdd v.id 1
            return V4f(x, float32 y)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Generic function with several operators``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let a = lerpGeneric v.c.XYZ v.n 0.5f
            let b = lerpGeneric v.c.X v.c.Y 0.25f
            return V4f(a, b)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Generic function calling a generic function``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            return V4f(addTwice v.c.XYZ v.n, 1.0f)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``GenericOne is folded``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let a = increment v.id
            let b = increment v.c.X
            let c = increment v.n
            return V4f(c, float32 a + b)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``GenericZero accumulator in a loop``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let arr = Arr<N<4>, V3f>()
            arr.[0] <- v.n
            arr.[1] <- v.c.XYZ
            arr.[2] <- v.n * 2.0f
            arr.[3] <- v.c.XYZ * 2.0f
            return V4f(sumArr arr, 1.0f)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Generic comparison``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let a = maxOf v.id 3
            let b = maxOf v.c.X v.c.Y
            return V4f(float32 a + b)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Explicit member constraint``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            return V4f(lengthOf v.n + lengthOf v.c)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Generic conversion and math intrinsic``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            return V4f(squareRoot (toFloat v.id) + squareRoot v.c.X)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Inline attribute on a generic function``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            return V4f(scaleInline v.n 2.0f, scaleInline v.c.X 3.0f)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Generic function with a constant flag is specialized``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            return V4f(pick true v.c.XYZ v.n + pick false v.c.XYZ v.n, 1.0f)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Generic function called from a utility function``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            return V4f(addVectors v.c.XYZ v.n, 1.0f)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Generic function without constraints``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let a = select (v.id > 0) v.c.XYZ v.n
            let b = select (v.id > 1) v.id 2
            return V4f(a, float32 b)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``Generic record type``() =
    Setup.Run()

    let frag (v : Vertex) =
        fragment {
            let p = swap { first = v.c.XYZ; second = v.n }
            let q = swap { first = v.id; second = 1 }
            return V4f(p.first, float32 q.first)
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]
