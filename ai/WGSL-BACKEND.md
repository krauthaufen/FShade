# WGSL / WebGPU Backend

`FShade.WGSL` compiles a linked imperative `Module` to [WGSL](https://www.w3.org/TR/WGSL/)
source plus a reflected interface that a WebGPU host can bind without parsing
the shader text.

It is a second backend next to `FShade.GLSL`. It reuses the imperative lowering
(`ModuleCompiler.compile`), the sampler-splitting pass and the GLSL intrinsic
table, and only replaces assembly (types, layout, statements, entry points).

## Entry Points

```fsharp
open FShade
open FShade.WGSL

let shader : WGSLShader =
    effect
    |> Effect.toModule { EffectConfig.empty with lastStage = ShaderStage.Fragment; outputs = Map.ofList [ "Colors", (typeof<V4f>, 0) ] }
    |> ModuleCompiler.compileWGSL wgsl      // wgsl = { group = 0 }

shader.code          // one WGSL module containing every stage's entry point
shader.iface         // bindings, offsets, vertex attributes
```

`ModuleCompiler.compileWGSL` (`src/Libs/FShade.WGSL/Backends.fs`) runs
`ModuleCompiler.compile` with a `Compiler.Backend` that maps .NET methods to the
GLSL intrinsic table, then `SamplerSplitter.splitTexturesAndSamplers` (WGSL
requires separate `texture_*` and `sampler` bindings), then `Assemble.assemble`.

Because the GLSL intrinsic table is reused, every Aardvark/F# function already
supported by the GLSL backend is recognised. Names that differ in WGSL
(`inversesqrt` -> `inverseSqrt`, `dFdx` -> `dpdx`, `isnan` -> `isNan`, ...) are
translated in `src/Libs/FShade.WGSL/Intrinsics.fs`; anything without a WGSL
equivalent fails at compile time with an explicit message.

## Bindings

All bindings live in one bind group (`Config.group`, default `0`). Bindings are
assigned deterministically in this order:

1. uniform buffers (one per `uniform?Scope` group, sorted by scope name)
2. storage buffers (`StorageBuffer` scope, one binding per buffer)
3. textures
4. samplers

Each texture and sampler gets its own binding: a `sampler2d` named `DiffuseTexture`
becomes `DiffuseTextureTEX` and `DiffuseTextureSAM`. Sampler arrays are not
supported yet.

Loose uniforms (no scope) are grouped into a synthetic buffer named `Uniforms`.

## Compute Shaders

`ComputeShader.toModule` produces a module with a single `@compute` entry point
named `cs_main`:

```fsharp
let shader (dst : int[]) (src : int[]) =
    compute {
        let id = getGlobalId()
        dst.[id.X] <- src.[id.X] + 1
    }

let wgslShader =
    shader
    |> ComputeShader.ofFunction V3i.MaxValue   // [<LocalSize>] on the function
    |> ComputeShader.toModule
    |> ModuleCompiler.compileWGSL wgsl
```

- `@workgroup_size` comes from `EntryDecoration.LocalSize` (the `[<LocalSize>]`
  attribute or the `maxLocalSize` argument). A module cannot mix entry points
  with different workgroup sizes.
- WGSL exposes the compute builtins as entry-point parameters. The backend
  declares `var<private>` globals (`cs_global_id`, `cs_local_id`,
  `cs_local_index`, `cs_workgroup_id`, `cs_num_workgroups`) and copies the
  parameters into them at the top of the entry point, so helper functions can
  read the builtins too.
- `getWorkGroupSize()` reads the module-level
  `const cs_workgroup_size = vec3<i32>(X, Y, Z);`.
- `barrier()` becomes `workgroupBarrier()`.
- `allocateShared<'a> n` becomes `var<workgroup> name: array<T, n>;` and
  `allocateSharedValue<'a>()` becomes `var<workgroup> name: T;` (compute only).
- Array parameters become `var<storage, read|read_write>` bindings, exactly like
  storage buffers in graphics stages.

## Program Interface

```fsharp
type WGSLShader = { code : string; iface : WGSLShaderInterface }

type WGSLShaderInterface =
    {
        stages         : WGSLStageInfo list
        uniformBuffers : WGSLUniformBuffer list
        storageBuffers : WGSLStorageBuffer list
        textures       : WGSLTextureBinding list
        samplers       : WGSLSamplerBinding list
    }
```

| Field | Content |
|-------|---------|
| `stages` | per entry point: `stage`, `entry` (e.g. `vs_main`), `inputs`, `outputs` |
| `uniformBuffers` | `group`, `binding`, `name` (struct), `varName`, `scope`, `fields`, `size` |
| `WGSLBufferField` | `name`, `ctype`, `offset`, `size` — use `offset` to upload |
| `storageBuffers` | `group`, `binding`, `name`, `typeName`, `access` (`read`/`read_write`) |
| `textures` / `samplers` | `group`, `binding`, `name`, `typeName` |
| `inputs` / `outputs` | `name`, `semantic`, `location`, `typeName`, `ctype` |

**Uniform field order is alphabetical** (`CUniform.mergeMany` sorts by name), so
the host must use `offset` rather than assuming declaration order. Offsets follow
the WGSL layout rules (`f32` 4/4, `vec2` 8/8, `vec3` 12/16, `vec4` 16/16,
`matCxR` = `C` columns of stride `roundUp(align(vecR), size(vecR))`).

Arrays in the **uniform** address space must have an element stride that is a
multiple of 16 bytes. Violations are reported with the member path at compile
time. Storage buffers have no such restriction.

## Generated Code Shape

```wgsl
struct GlobalsData {
    bottom: vec4<f32>,
    top: vec4<f32>,
};
@group(0) @binding(0) var<uniform> globals: GlobalsData;

struct vs_main_input {
    @location(0) Positions: vec4<f32>,
};
struct vs_main_output {
    @builtin(position) Positions: vec4<f32>,
    @location(0) TexCoord: vec2<f32>,
};

@vertex
fn vs_main(input: vs_main_input) -> vs_main_output {
    var output: vs_main_output;
    output.Positions = input.Positions;
    output.TexCoord = ((input.Positions.xy * 0.5) + vec2<f32>(0.5, 0.5));
    return output;
}

struct fs_main_input { @location(0) TexCoord: vec2<f32>, };
struct fs_main_output { @location(0) Colors: vec4<f32>, };

@fragment
fn fs_main(input: fs_main_input) -> fs_main_output {
    var output: fs_main_output;
    var t: f32 = clamp(input.TexCoord.y, 0.0, 1.0);
    output.Colors = ((globals.bottom * (1.0 - t)) + (globals.top * t));
    return output;
}
```

- Entry points are named `<stage-prefix>_<entryName>` (`vs_main`, `fs_main`) and
  their structs `<entry>_input` / `<entry>_output`, so several stages can share
  one module.
- `CEntryDef` outputs become struct fields; `CWriteOutput` assigns to a mutable
  `var output` that is returned at the end (an explicit early `return` is
  preserved).
- Helper functions become ordinary `fn`s. FShade `ref`/`out` parameters become
  `ptr<function, T>` parameters, call sites pass `&x`, and accesses are emitted
  as `(*x)`.

## Type Mapping

| FShade / .NET | WGSL |
|---------------|------|
| `bool` | `bool` |
| `int32` / `uint32` | `i32` / `u32` |
| `float32` | `f32` |
| `V2f` / `V3f` / `V4f` (and colors) | `vec2<f32>` / `vec3<f32>` / `vec4<f32>` |
| `M44f` etc. | `matCxR<f32>` (`C` = columns) |
| `Arr<N<n>,T>` / fixed arrays | `array<T, N>` |
| `.NET` array (`CPointer`) | `array<T>` (storage buffers only) |
| record / tuple / union | `struct` (union tag included) |
| `Sampler2d` etc. | `texture_2d<f32>` + `sampler` |
| `Sampler2dShadow` | `texture_depth_2d` + `sampler_comparison` |

8/16/64-bit numeric types, `bool` in buffers, storage images and matrix-to-matrix
conversions are rejected with an explicit message (WebGPU has no such types).

## Intrinsics

- Simple GLSL names are reused (`sin`, `mix`, `smoothstep`, `determinant`, ...).
- Renames: `inversesqrt` -> `inverseSqrt`, `dFdx`/`dFdy` (+ `Fine`/`Coarse`) ->
  `dpdx`/`dpdy` (+ `Fine`/`Coarse`), `isnan`/`isinf` -> `isNan`/`isInf`,
  `faceforward` -> `faceForward`.
- `atan` with two arguments becomes `atan2`.
- GLSL templates (`"clamp({0}, 0, 1)"`) are substituted and emitted; templates
  containing GLSL-only constructors (`ivec*`, `vec*`, `gl_*`) are rejected.
- Texture functions: `texture` -> `textureSample`, `textureLod` ->
  `textureSampleLevel`, `textureGrad` -> `textureSampleGrad`, `texelFetch` ->
  `textureLoad`, `textureSize` -> `textureDimensions`, `textureSamples` ->
  `textureNumSamples`, `textureQueryLevels` -> `textureNumLevels`.
- `discard` becomes the WGSL `discard;` statement.
- `mod` on floats is emitted as `a - b * floor(a / b)` to keep GLSL's floored
  semantics (`%` truncates in WGSL).

## Matrix Convention

The backend uses the same convention as `glsl430` (`reverseMatrixLogic = true`):
Aardvark matrices are row-major and are uploaded unchanged. Consequently matrix
products swap their operands (`l * r` becomes `(r * l)`), matrix element access
is `m[row][col]`, `CMatrixFromRows` is emitted directly and `CMatrixFromCols`
wraps a `transpose`. This makes a `M44f` upload byte-compatible with
`mat4x4<f32>`.

## Builtins

| FShade semantic | Stage | WGSL |
|-----------------|-------|------|
| `VertexId` | vertex input | `@builtin(vertex_index)` (`i32(...)` at use) |
| `InstanceId` | vertex input | `@builtin(instance_index)` (`i32(...)` at use) |
| `Positions` | vertex output | `@builtin(position)` |
| `FragCoord` | fragment input | `@builtin(position)` |
| `FrontFacing` | fragment input | `@builtin(front_facing)` |
| `SampleId` | fragment input | `@builtin(sample_index)` |
| `SampleMask` | fragment in/out | `@builtin(sample_mask)` |
| `Depth` | fragment output | `@builtin(frag_depth)` |

Everything else is a `@location(n)` varying. Input/output locations are assigned
in declaration order (outputs honour `ParameterDecoration.Slot`).

## Stages WebGPU Does Not Have

WGSL only defines `@vertex`, `@fragment` and `@compute`. There is no geometry
or tessellation stage, and hardware ray tracing is still an open proposal
(gpuweb#11054 / gpuweb#11056), not part of WebGPU. The backend therefore
rejects those stages with an explicit message instead of emitting invalid
WGSL:

| FShade stage | Supported WebGPU approach |
|--------------|---------------------------|
| `Geometry` | Compute shader writing vertices/indices to storage buffers, then `drawIndirect` |
| `TessControl` / `TessEval` | Tessellate on the CPU or in a compute shader, then draw the generated vertices |
| `RayGeneration` / `ClosestHit` / ... | Compute shader with explicit BVH traversal (software ray tracing), or the GLSL backend for native Vulkan/D3D12 |

Geometry and tessellation emulation is a host-side pipeline (storage buffers,
indirect draws, dispatch), not a shader-stage translation: WGSL has no syntax
for either stage.

## Limitations

- Only **vertex**, **fragment** and **compute** stages. This is a WebGPU
  restriction, not a missing feature: WGSL has no geometry or tessellation
  stages, and the raytracing proposals are not shipped.
- Atomics (`Atomic.*`) are not translated yet.
- No storage images (`Image2d<...>`), no `Debug.Printf`.
- Array/cube-array textures cannot be sampled yet (WGSL wants the array index as
  a separate argument; the GLSL intrinsic packs it into the coordinate).
- Uniform arrays with a non-16-byte element stride are rejected (WGSL rule).
- `EffectConfig` output slots still have to be supplied by the caller, exactly
  like the GLSL backend.

## Validation

The test project writes every compiled module to `/tmp/wgsl` and the generated
modules have been validated with Deno's WebGPU implementation:

```ts
const device = await (await navigator.gpu.requestAdapter())!.requestDevice();
const module = device.createShaderModule({ code });
console.log((await module.getCompilationInfo()).messages);
```

`dotnet test src/Tests/FShade.WGSL.Tests` compiles the sample shaders (graphics
and compute) and checks the emitted constructs; Deno validation is an extra
manual step (no CI dependency).

**Source Files:**
- `src/Libs/FShade.WGSL/Keywords.fs` (reserved words, identifier mangling)
- `src/Libs/FShade.WGSL/Types.fs` (`WGSLType`, layout, interface records)
- `src/Libs/FShade.WGSL/Intrinsics.fs` (GLSL -> WGSL intrinsic names)
- `src/Libs/FShade.WGSL/Assembler.fs` (bindings, statements, expressions, entries)
- `src/Libs/FShade.WGSL/Backends.fs` (`WGSLBackend`, `wgsl`, `ModuleCompiler.compileWGSL`)
- `src/Tests/FShade.WGSL.Tests/` (sample shaders and compile tests)
