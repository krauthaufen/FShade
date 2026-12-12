namespace FShade.WGSL

open System
open System.Collections.Generic

/// Translation of FShade's GLSL-flavoured intrinsic names (as produced by the
/// table in `FShade.GLSL`) into WGSL builtins.
///
/// The overwhelming majority of GLSL builtins have the same spelling in WGSL.
/// Only the entries in `renamed` differ, and `resolve` rejects anything that
/// WGSL does not provide so that a missing implementation fails at compile
/// time instead of producing invalid WGSL.
module WGSLIntrinsics =

    let private renamed =
        dict [
            // WGSL uses camelCase for these
            "inversesqrt", "inverseSqrt"
            "isnan", "isNan"
            "isinf", "isInf"
            "faceforward", "faceForward"
            "dFdx", "dpdx"
            "dFdy", "dpdy"
            "dFdxFine", "dpdxFine"
            "dFdyFine", "dpdyFine"
            "dFdxCoarse", "dpdxCoarse"
            "dFdyCoarse", "dpdyCoarse"
        ]

    /// Builtins that exist in WGSL and may be emitted verbatim.
    let private builtins =
        HashSet<string>(
            [|
                // logical / vector
                "all"; "any"; "select"
                // common math
                "abs"; "acos"; "acosh"; "asin"; "asinh"; "atan"; "atan2"; "atanh"
                "ceil"; "clamp"; "cos"; "cosh"; "cross"; "degrees"; "determinant"
                "distance"; "dot"; "exp"; "exp2"; "faceForward"; "floor"; "fma"
                "fract"; "inverseSqrt"; "ldexp"; "length"; "log"; "log2"; "max"
                "min"; "mix"; "modf"; "normalize"; "pow"; "radians"; "reflect"
                "refract"; "round"; "sign"; "sin"; "sinh"; "smoothstep"; "sqrt"
                "step"; "tan"; "tanh"; "transpose"; "trunc"
                // integer
                "countOneBits"; "countLeadingZeros"; "countTrailingZeros"
                "firstLeadingBit"; "firstTrailingBit"; "reverseBits"
                "extractBits"; "insertBits"
                // floating point bit reinterpretation
                "bitcast"
                // derivatives
                "dpdx"; "dpdy"; "fwidth"
                "dpdxCoarse"; "dpdxFine"; "dpdyCoarse"; "dpdyFine"
                "fwidthCoarse"; "fwidthFine"
                // textures
                "textureDimensions"; "textureGather"; "textureGatherCompare"
                "textureLoad"; "textureNumLayers"; "textureNumLevels"
                "textureNumSamples"; "textureSample"; "textureSampleBias"
                "textureSampleCompare"; "textureSampleCompareLevel"
                "textureSampleGrad"; "textureSampleLevel"
                // barriers
                "workgroupBarrier"; "storageBarrier"; "textureBarrier"
                // packing
                "pack4x8snorm"; "pack4x8unorm"; "pack2x16snorm"; "pack2x16unorm"
                "pack2x16float"; "unpack4x8snorm"; "unpack4x8unorm"
                "unpack2x16snorm"; "unpack2x16unorm"; "unpack2x16float"
            |]
        )

    /// Translates a GLSL intrinsic name to a WGSL builtin name.
    /// `arity` is needed because `atan` is overloaded (1 arg: atan, 2 args: atan2).
    let resolve (arity : int) (name : string) : string =
        let name =
            if name = "atan" && arity = 2 then "atan2"
            else
                match renamed.TryGetValue name with
                | true, v -> v
                | _ -> name

        if builtins.Contains name then name
        else
            failwithf "[WGSL] the intrinsic '%s' has no WGSL equivalent (called with %d argument(s))" name arity

    /// Templates coming from the GLSL table (e.g. `"clamp({0}, 0, 1)"`) can
    /// usually be emitted verbatim. Reject the ones that mention GLSL-only
    /// constructors so the failure is explicit. Only the template itself is
    /// checked: substituted arguments are already valid WGSL.
    let validateTemplate (template : string) =
        let bad =
            [ "ivec"; "uvec"; "bvec"; "dvec"; "vec2("; "vec3("; "vec4("
              "mat2("; "mat3("; "mat4("; "i64vec"; "u64vec"
              "mod("; "inversesqrt"; "dFdx"; "dFdy"; "texture(";
              "texelFetch"; "gl_" ]

        for b in bad do
            if template.Contains b then
                failwithf "[WGSL] the intrinsic template '%s' expands to GLSL-only code" template

        template
