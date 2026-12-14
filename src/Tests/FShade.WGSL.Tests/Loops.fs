module Loops

open Aardvark.Base
open FShade
open FShade.Tests
open System.Text.RegularExpressions
open NUnit.Framework

type Vertex =
    { [<Position>] pos: V4f }

[<Test>]
let ``For loop int32``() =
    Setup.Run()

    let frag () =
        fragment {
            let mutable res = 0
            for i0 = 0 to 1 do        res <- res + i0
            for i1 = 1 downto 0 do    res <- res + i1
            for i2 in 0 .. 1 do       res <- res + i2
            for i3 in 0 .. 2 .. 4 do  res <- res + i3
            for i4 in 4 .. -2 .. 0 do res <- res + i4
            return res
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``For loop unrolled int32``() =
    Setup.Run()

    let frag () =
        fragment {
            let mutable res = 0
            for i0 = unroll 0 to 1 do        res <- res + i0
            for i1 = 1 downto unroll 0 do    res <- res + i1
            for i2 in unroll 0 .. 1 do       res <- res + i2
            for i3 in unroll 0 .. 2 .. 4 do  res <- res + i3
            for i4 in unroll 4 .. -2 .. 0 do res <- res + i4
            return res
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``For loop int32 unroll with match`` () =
    Setup.Run()

    let frag (switch : int) (v : Vertex) =
        fragment {
            let mutable res = V3f.OOO

            for i in unroll 0 .. 5 do
                let p =
                    match i with
                    | 0 -> v.pos.XYZ
                    | 1 -> v.pos.XZY
                    | 2 -> v.pos.YZX
                    | 3 -> v.pos.YXZ
                    | 4 -> v.pos.ZYX
                    | _ -> v.pos.ZXY
                //let p = if i = 0 then v.pos.XYZ
                //        else if i = 1 then v.pos.XZY
                //        else if i = 2 then v.pos.YZX
                //        else if i = 3 then v.pos.YXZ
                //        else if i = 4 then v.pos.ZYX
                //        else v.pos.ZXY
                res <- res + p
            return V4f(res, 1.0f)
        }

    WGSL.shouldCompile [ Effect.ofFunction (frag 1) ]

[<Test>]
let ``For loop float32``() =
    Setup.Run()

    let frag () =
        fragment {
            let mutable res = 0.0f
            for i0 = 0.0f to 1.0f do           res <- res + i0
            for i1 in 0.0f .. 1.0f do          res <- res + i1
            for i2 in 0.0f .. 0.5f .. 2.0f do  res <- res + i2
            for i3 in 2.0f .. -0.5f .. 0.0f do res <- res + i3
            return res
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``For loop unrolled float32``() =
    Setup.Run()

    let frag () =
        fragment {
            let mutable res = 0.0f
            for i0 = unroll 0.0f to 1.0f do           res <- res + i0
            for i1 in 0.0f .. unroll 1.0f do          res <- res + i1
            for i2 in 0.0f .. unroll 0.5f .. 2.0f do  res <- res + i2
            for i3 in unroll 2.0f .. -0.5f .. 0.0f do res <- res + i3
            return res
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``For loop uint32``() =
    Setup.Run()

    let frag () =
        fragment {
            let mutable res = 0u
            for i0 = 0u to 1u do        res <- res + i0
            for i1 in 0u .. 1u do       res <- res + i1
            for i2 in 0u .. 2u .. 4u do res <- res + i2
            return res
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]

[<Test>]
let ``For loop unrolled uint32``() =
    Setup.Run()

    let frag () =
        fragment {
            let mutable res = 0u
            for i0 = 0u to unroll 1u do        res <- res + i0
            for i1 in unroll 0u .. 1u do       res <- res + i1
            for i2 in 0u .. 2u .. unroll 4u do res <- res + i2
            return res
        }

    WGSL.shouldCompile [ Effect.ofFunction frag ]