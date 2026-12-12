namespace FShade.Tests.WGSL

open Aardvark.Base
open FShade

/// Shaders used by the WGSL backend tests. They deliberately cover the feature
/// set the WebGPU demos need: builtin vertex indices, uniform blocks, vertex
/// attributes/varyings, textures + samplers, derivatives and `discard`.
module Shaders =

    type UniformScope with
        member x.top : V4f = uniform?Globals?top
        member x.bottom : V4f = uniform?Globals?bottom
        member x.mvp : M44f = uniform?Globals?mvp
        member x.time : float32 = uniform?Globals?time
        member x.sunDir : V3f = uniform?Globals?sunDir

    let diffuse =
        sampler2d {
            texture uniform?DiffuseTexture
            filter Filter.MinMagLinear
            addressU WrapMode.Clamp
            addressV WrapMode.Clamp
        }

    // ------------------------------------------------------------------
    // fullscreen gradient (vertex_index builtin, no vertex buffer)
    // ------------------------------------------------------------------

    type ScreenVertex =
        {
            [<Position>] pos : V4f
        }

    type ScreenFragment =
        {
            [<Position>] pos : V4f
            [<Semantic("TexCoord")>] tc : V2f
        }

    let fullscreen (v : ScreenVertex) =
        vertex {
            return {
                pos = v.pos
                tc = v.pos.XY * 0.5f + V2f(0.5f, 0.5f)
            }
        }

    let gradient (v : ScreenFragment) =
        fragment {
            let t = clamp 0.0f 1.0f v.tc.Y
            return uniform.bottom * (1.0f - t) + uniform.top * t
        }

    /// Fragment stage without inputs: the generated WGSL entry point still
    /// needs an empty parameter list (`fn fs_main() -> ...`).
    let constantFrag () =
        fragment {
            return V4f(1.0f, 0.0f, 0.0f, 1.0f)
        }

    type FullscreenVertex =
        {
            [<VertexId>] id : int
        }

    /// Same as `fullscreen`, but generates the triangle from `vertex_index`
    /// instead of a vertex buffer.
    let fullscreenTri (v : FullscreenVertex) =
        vertex {
            let p =
                match v.id with
                | 0 -> V2f(-1.0f, -1.0f)
                | 1 -> V2f(3.0f, -1.0f)
                | _ -> V2f(-1.0f, 3.0f)

            return {
                pos = V4f(p, 0.0f, 1.0f)
                tc = p * 0.5f + V2f(0.5f, 0.5f)
            }
        }

    // ------------------------------------------------------------------
    // textured quad (mvp uniform + sampler)
    // ------------------------------------------------------------------

    type TexturedVertex =
        {
            [<Position>] pos : V4f
            [<Semantic("TexCoord")>] tc : V2f
        }

    let texturedQuad (v : TexturedVertex) =
        vertex {
            return { v with pos = uniform.mvp * v.pos }
        }

    let texturedQuadFrag (v : TexturedVertex) =
        fragment {
            return diffuse.Sample(v.tc)
        }

    // ------------------------------------------------------------------
    // procedural (derivatives, discard, math)
    // ------------------------------------------------------------------

    type WaveFragment =
        {
            [<Position>] pos : V4f
            [<Semantic("TexCoord")>] tc : V2f
        }

    let waves (v : WaveFragment) =
        fragment {
            let t = uniform.time
            let w =
                sin (v.tc.X * 12.0f + t * 1.7f) * 0.5f +
                sin (v.tc.Y * 9.0f - t * 1.3f) * 0.3f +
                sin ((v.tc.X + v.tc.Y) * 17.0f + t * 2.1f) * 0.2f

            let h = Fun.Smoothstep(w, 0.0f, 1.0f)
            if h < 0.05f then discard ()

            let n = Vec.normalize (V3f(ddx h, ddy h, 1.0f))
            let d = max 0.0f (Vec.dot n uniform.sunDir)
            return V4f(h, d, 1.0f - h, 1.0f)
        }

    // ------------------------------------------------------------------
    // helper functions (kept as WGSL functions)
    // ------------------------------------------------------------------

    [<ReflectedDefinition>]
    let fresnel (f0 : V3f) (n : V3f) (v : V3f) =
        let c = max 0.0f (Vec.dot n v)
        f0 + (V3f(1.0f) - f0) * Fun.Pow(1.0f - c, 5.0f)

    [<ReflectedDefinition>]
    let envColor (r : V3f) =
        let t = clamp 0.0f 1.0f (r.Y * 0.5f + 0.5f)
        V3f(0.05f, 0.12f, 0.25f) * (1.0f - t) + V3f(0.6f, 0.8f, 1.0f) * t

    let shade (v : WaveFragment) =
        fragment {
            let n = Vec.normalize (V3f(ddx v.tc.X, ddy v.tc.Y, 1.0f))
            let viewDir = Vec.normalize (V3f(0.0f, 0.3f, 1.0f))
            let f = fresnel (V3f(0.02f)) n viewDir
            let e = envColor (Vec.reflect -viewDir n)
            let c = e * f + V3f(0.02f, 0.05f, 0.08f) * (1.0f - f)
            return V4f(c, 1.0f)
        }

    /// A `let` inside the branch of a value conditional cannot be emitted as
    /// an expression, so the compiler hoists it into a `helper<n>` function.
    [<ReflectedDefinition; Inline>]
    let branchy (cond : bool) (x : float32) =
        if cond then
            let a = x * x
            a * a + a
        else
            0.0f

    let helperShader (v : WaveFragment) =
        fragment {
            return V4f(branchy (v.tc.X > 0.5f) v.tc.Y + branchy (v.tc.X > 0.25f) v.tc.Y)
        }

    [<ReflectedDefinition>]
    let addScaled (acc : ref<V3f>) (v : V3f) (s : float32) =
        acc := !acc + v * s

    let refShader (v : WaveFragment) =
        fragment {
            let mutable acc = V3f.Zero
            addScaled &&acc (V3f(1.0f, 0.0f, 0.0f)) 0.5f
            addScaled &&acc (V3f(0.0f, 1.0f, 0.0f)) v.tc.X
            return V4f(acc, 1.0f)
        }

    // ------------------------------------------------------------------
    // loop + conditional (statement emission)
    // ------------------------------------------------------------------

    type LoopFragment =
        {
            [<Position>] pos : V4f
            [<Semantic("TexCoord")>] tc : V2f
        }

    let accumulate (v : LoopFragment) =
        fragment {
            let mutable acc = 0.0f
            for i in 0 .. 7 do
                acc <- acc + sin (v.tc.X * float32 i + uniform.time) * 0.125f
            let c = if acc > 0.0f then V4f(acc, 0.0f, 0.0f, 1.0f) else V4f(0.0f, -acc, 0.0f, 1.0f)
            return c
        }

    // ------------------------------------------------------------------
    // compute shaders
    // ------------------------------------------------------------------

    [<LocalSize(X = 8, Y = 4, Z = 2)>]
    let computeNop () =
        compute {
            ()
        }

    /// Reads one storage buffer and writes another using the global id.
    let computeCopy (dst : int[]) (src : int[]) =
        compute {
            let id = getGlobalId()
            dst.[id.X] <- src.[id.X] + 1
        }

    [<ReflectedDefinition>]
    let indexOfCell () =
        (getGlobalId()).X

    /// A helper function (not the entry point) reads a compute builtin.
    let computeHelper (dst : int[]) =
        compute {
            dst.[indexOfCell()] <- 42
        }

    [<LocalSize(X = 4, Y = 2, Z = 1)>]
    let computeWorkgroup (dst : int[]) =
        compute {
            let id = getGlobalId()
            let s = getWorkGroupSize()
            dst.[id.X] <- s.X + s.Y + s.Z
        }

    /// Workgroup memory + a barrier: every invocation writes one element,
    /// then reads the mirrored element written by another invocation.
    let computeShared (dst : int[]) =
        compute {
            let shared = allocateShared<int> 64
            let id = getGlobalId()
            let lid = getLocalIndex()
            shared.[lid] <- dst.[id.X]
            barrier()
            dst.[id.X] <- shared.[63 - lid]
        }

    /// Scalar workgroup memory (`allocateSharedValue`).
    let computeSharedValue (dst : int[]) =
        compute {
            let sum = allocateSharedValue<int>()
            let id = getLocalIndex()
            if id = 0 then sum.Value <- 0
            barrier()
            dst.[id] <- sum.Value
        }

    // ------------------------------------------------------------------
    // stages WebGPU does not have (diagnostics tests)
    // ------------------------------------------------------------------

    type StageVertex =
        {
            [<Position>] pos : V4f
        }

    let stageVertex (v : StageVertex) =
        vertex { return v }

    let stageGeometry (t : Triangle<StageVertex>) =
        triangle {
            yield t.P0
            yield t.P1
            yield t.P2
        }

    let stageTessellation (t : Patch<3 N, StageVertex>) =
        tessellation {
            let! coord = tessellateTriangle 2.0f (2.0f, 2.0f, 2.0f)
            let p = t.[0].pos * coord.X + t.[1].pos * coord.Y + t.[2].pos * coord.Z
            return { t.[0] with pos = p }
        }

    let stageRaygen (_ : RayGenerationInput) =
        raygen { () }
