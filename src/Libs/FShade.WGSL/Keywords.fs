namespace FShade.WGSL

open System
open System.Text
open System.Collections.Generic

/// Raised when a shader uses a feature that WGSL / WebGPU does not provide
/// (as opposed to an internal error of the backend).
type WGSLUnsupportedException(message : string) =
    inherit NotSupportedException(message)

[<AutoOpen>]
module internal Errors =
    /// Fails because WGSL / WebGPU lacks the requested feature.
    let unsupported fmt =
        Printf.kprintf (fun s -> raise (WGSLUnsupportedException("[WGSL] " + s))) fmt

/// Identifier handling for WGSL.
///
/// WGSL has a comparatively large reserved-word set (keywords plus words reserved
/// for future use) and also forbids shadowing predeclared type names. FShade
/// identifiers come from .NET method/field names and compiler-generated names, so
/// they need normalising before they can be emitted.
module Keywords =

    let private words =
        HashSet<string>(
            [|
                // actual WGSL keywords
                "alias"; "break"; "case"; "const"; "const_assert"; "continue"
                "continuing"; "default"; "diagnostic"; "discard"; "else"; "enable"
                "false"; "fn"; "for"; "if"; "let"; "loop"; "override"; "requires"
                "return"; "struct"; "switch"; "true"; "var"; "while"

                // reserved for future use
                "NULL"; "Self"; "abstract"; "active"; "alignas"; "alignof"; "as"
                "asm"; "asm_fragment"; "async"; "attribute"; "auto"; "await"
                "become"; "binding_array"; "cast"; "catch"; "class"; "co_await"
                "co_return"; "co_yield"; "coherent"; "column_major"; "common"
                "compile"; "compile_fragment"; "concept"; "const_cast"; "consteval"
                "constexpr"; "constinit"; "crate"; "debugger"; "decltype"; "delete"
                "demote"; "demote_to_helper"; "do"; "dynamic_cast"; "enum"
                "explicit"; "export"; "extends"; "extern"; "external"; "fallthrough"
                "filter"; "final"; "finally"; "friend"; "from"; "fxgroup"; "get"
                "goto"; "groupshared"; "highp"; "impl"; "implements"; "import"
                "inline"; "instanceof"; "interface"; "layout"; "lowp"; "macro"
                "macro_rules"; "match"; "mediump"; "meta"; "mod"; "module"; "move"
                "mut"; "mutable"; "namespace"; "new"; "nil"; "noexcept"; "noinline"
                "nointerpolation"; "noperspective"; "null"; "nullptr"; "of"
                "operator"; "package"; "packoffset"; "partition"; "pass"; "patch"
                "pixelfragment"; "precise"; "precision"; "premerge"; "priv"
                "protected"; "pub"; "public"; "readonly"; "ref"; "regardless"
                "register"; "reinterpret_cast"; "require"; "resource"; "restrict"
                "self"; "set"; "shared"; "sizeof"; "smooth"; "snorm"; "static"
                "static_assert"; "static_cast"; "std"; "subroutine"; "super"
                "target"; "template"; "this"; "thread_local"; "throw"; "trait"
                "try"; "type"; "typedef"; "typeid"; "typename"; "typeof"; "union"
                "unless"; "unorm"; "unsafe"; "unsized"; "use"; "using"; "varying"
                "virtual"; "volatile"; "wgsl"; "where"; "with"; "writeonly"; "yield"

                // predeclared types (shadowing these is rejected by the WGSL validator)
                "bool"; "f16"; "f32"; "i32"; "u32"
                "vec2"; "vec3"; "vec4"; "vec2f"; "vec3f"; "vec4f"
                "vec2h"; "vec3h"; "vec4h"; "vec2i"; "vec3i"; "vec4i"
                "vec2u"; "vec3u"; "vec4u"
                "mat2x2"; "mat2x3"; "mat2x4"; "mat3x2"; "mat3x3"; "mat3x4"
                "mat4x2"; "mat4x3"; "mat4x4"
                "mat2x2f"; "mat2x3f"; "mat2x4f"; "mat3x2f"; "mat3x3f"; "mat3x4f"
                "mat4x2f"; "mat4x3f"; "mat4x4f"
                "array"; "atomic"; "ptr"; "sampler"; "sampler_comparison"
                "texture_1d"; "texture_2d"; "texture_2d_array"; "texture_3d"
                "texture_cube"; "texture_cube_array"; "texture_multisampled_2d"
                "texture_storage_1d"; "texture_storage_2d"; "texture_storage_2d_array"
                "texture_storage_3d"; "texture_depth_2d"; "texture_depth_2d_array"
                "texture_depth_cube"; "texture_depth_cube_array"
                "texture_depth_multisampled_2d"
                "vec"; "mat"
            |]
        )

    let isReserved (name : string) =
        words.Contains name

    /// Produces a valid WGSL identifier. Invalid characters are replaced with
    /// underscores, leading digits and reserved words get a leading underscore.
    let sanitize (name : string) =
        let sb = StringBuilder(name.Length + 1)
        for c in name do
            if Char.IsLetterOrDigit c || c = '_' then
                sb.Append c |> ignore
            else
                sb.Append '_' |> ignore

        let mutable s = sb.ToString()
        if s.Length = 0 then s <- "x"
        if Char.IsDigit s.[0] then s <- "_" + s
        // WGSL forbids identifiers containing two consecutive underscores.
        while s.Contains "__" do s <- s.Replace("__", "_")
        if s.StartsWith "_" && s.Length > 1 && Char.IsDigit s.[1] then s <- "_x" + s.Substring 1
        // `wgsl_` is the prefix of every name the backend introduces itself.
        if isReserved s || s.StartsWith "wgsl_" then s <- "_" + s
        s
