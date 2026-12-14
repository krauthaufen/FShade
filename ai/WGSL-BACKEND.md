# WGSL / WebGPU Backend

`FShade.WGSL` compiles a linked imperative `Module` to [WGSL](https://www.w3.org/TR/WGSL/)
source plus a reflected interface that a WebGPU host can bind without parsing
the shader text.

It is a second backend next to `FShade.GLSL` and does not depend on it: it
shares the imperative lowering (`ModuleCompiler.compile`) and has its own types,
intrinsic table, sampler handling and assembler. Backend-neutral helpers live in
`FShade.Imperative` (e.g. `MethodTable`).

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
`ModuleCompiler.compile` with the WGSL `Compiler.Backend` and then
`Assemble.assemble`.

Features that WGSL / WebGPU does not have raise `WGSLUnsupportedException`
(a `NotSupportedException`) with a message naming the construct. Any other
exception is a bug in the backend.

## Bindings

All bindings live in one bind group (`Config.group`, default `0`). Bindings are
assigned deterministically in this order:

1. uniform buffers (one per `uniform?Scope` group, sorted by scope name)
2. storage buffers (`StorageBuffer` scope, one binding per buffer)
3. textures
4. samplers

WGSL has no combined samplers. A sampler `sam` becomes the two bindings
`samTexture` and `samSampler`; the interface links them to each other and to the
FShade texture name and `SamplerState`. Sampler-typed function parameters are
passed as a texture and a sampler argument. Arrays of samplers are rejected
(WebGPU has no binding arrays).

Loose uniforms (no scope) are grouped into a synthetic buffer named `Uniforms`.
`bool` uniforms are stored as `u32` (0 / 1), since `bool` is not host-shareable.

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
  declares `var<private>` globals (`wgsl_global_id`, `wgsl_local_id`,
  `wgsl_local_index`, `wgsl_workgroup_id`, `wgsl_num_workgroups`) and copies the
  parameters into them at the top of the entry point, so helper functions can
  read the builtins too.
- `getWorkGroupSize()` reads the module-level
  `const wgsl_workgroup_size = vec3<i32>(X, Y, Z);`.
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
| `WGSLBufferField` | `name`, `ctype`, `typeName`, `offset`, `size` — use `offset` to upload |
| `storageBuffers` | `group`, `binding`, `name`, `typeName`, `access` (`read`/`read_write`) |
| `textures` | `group`, `binding`, `name`, `typeName`, `sampler` (binding name of its sampler), `texture` (FShade texture name) |
| `samplers` | `group`, `binding`, `name`, `typeName`, `sampler` (FShade sampler name), `state` (`SamplerState`) |
| `inputs` / `outputs` | `name`, `semantic`, `location`, `typeName`, `ctype`, `interpolation` |

**Uniform field order is alphabetical** (`CUniform.mergeMany` sorts by name), so
the host must use `offset` rather than assuming declaration order. Offsets follow
the WGSL layout rules (`f32` 4/4, `vec2` 8/8, `vec3` 12/16, `vec4` 16/16,
`matCxR` = `C` columns of stride `roundUp(align(vecR), size(vecR))`).

Arrays in the **uniform** address space must have an element stride that is a
multiple of 16 bytes. Violations are reported with the member path at compile
time. Storage buffers have no such restriction. Struct members of uniform
buffers are emitted with `@align(16) @size(n)`, as the uniform address space
requires; the reflected offsets include that padding.

## Generated Code Shape

```wgsl
diagnostic(off, derivative_uniformity);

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
fn vs_main(wgsl_in: vs_main_input) -> vs_main_output {
    var wgsl_out: vs_main_output;
    wgsl_out.Positions = wgsl_in.Positions;
    wgsl_out.TexCoord = ((wgsl_in.Positions.xy * 0.5) + vec2<f32>(0.5, 0.5));
    return wgsl_out;
}

struct fs_main_input {
    @location(0) TexCoord: vec2<f32>,
};

struct fs_main_output {
    @location(0) Colors: vec4<f32>,
};

@fragment
fn fs_main(wgsl_in: fs_main_input) -> fs_main_output {
    var wgsl_out: fs_main_output;
    var t: f32 = clamp(wgsl_in.TexCoord.y, 0.0, 1.0);
    wgsl_out.Colors = ((globals.bottom * (1.0 - t)) + (globals.top * t));
    return wgsl_out;
}
```

- Entry points are named `<stage-prefix>_<entryName>` (`vs_main`, `fs_main`,
  `cs_main`) and their structs `<entry>_input` / `<entry>_output`, so several
  stages can share one module.
- Everything the backend introduces is prefixed `wgsl_` (`wgsl_in`, `wgsl_out`,
  temporaries `wgsl_tN`, helper functions such as `wgsl_inverse4`). User names
  starting with `wgsl_` and WGSL keywords are escaped, so they cannot collide.
- Fragment input locations are taken from the vertex outputs with the same
  semantic, so the stages always agree. Integer varyings get
  `@interpolate(flat)`; FShade interpolation modes are translated.
- Helper functions become ordinary `fn`s. FShade `ref`/`out` parameters become
  `ptr<function, T>` parameters. WGSL only accepts pointers to whole local
  variables, so any other argument (a buffer element, a vector component, a
  parameter) is copied into a temporary and written back after the call, which
  is what GLSL's `inout` does. Parameters that a function modifies are copied
  into a local `var` (WGSL parameters are immutable).
- WGSL has no conditional expression. `if a then b else c` becomes `select`
  only when both sides are free of calls and of scalar or vector type;
  otherwise the condition is hoisted into an `if` statement, so side effects
  happen only in the taken branch. `&&` / `||` with calls on the right-hand
  side are hoisted the same way.
- Implicit-LOD sampling (`textureSample`) only exists in fragment shaders. In
  code that is reachable from another stage it is emitted as
  `textureSampleLevel(..., 0.0)`. `diagnostic(off, derivative_uniformity)`
  allows sampling inside non-uniform control flow, as GLSL does.

## Type Mapping

| FShade / .NET | WGSL |
|---------------|------|
| `bool` | `bool` (`u32` inside buffers) |
| `int32` / `uint32` | `i32` / `u32` |
| `float32` | `f32` |
| `V2f` / `V3f` / `V4f` (and colors) | `vec2<f32>` / `vec3<f32>` / `vec4<f32>` |
| `M44f` etc. | `matCxR<f32>`, where a WGSL column holds an FShade row |
| `Arr<N<n>,T>` / fixed arrays | `array<T, N>` |
| `.NET` array (`CPointer`) | `array<T>` (storage buffers only) |
| record / tuple / union | `struct` (union tag included) |
| `Sampler2d` etc. | `texture_2d<f32>` + `sampler` |
| `Sampler2dShadow` etc. | `texture_depth_2d` + `sampler_comparison` |
| `IntSampler2d` etc. | `texture_2d<i32>` (load only, WGSL cannot sample integer textures) |

8/16/64-bit numeric types (including `double` and byte colors), 1D-array and
3D-shadow samplers, storage images and matrices or booleans as varyings are
rejected with an explicit message (WGSL has no such types).

## Intrinsics

`src/Libs/FShade.WGSL/Intrinsics.fs` maps .NET methods to *operations*
(`"clamp"`, `"pow"`, `"inverse"`, ...), not to text. `Emit.emitOperation` in
`Assembler.fs` produces the WGSL for an operation from the argument types,
because WGSL has neither implicit conversions nor scalar/vector overloads:

- scalar arguments of vector builtins are splatted (`clamp(v, vec3<f32>(0.0), ...)`),
  integer arguments of float builtins are converted;
- vector `=` / `<>` become `all(a == b)` / `any(a != b)`, matrices use a
  generated comparison helper;
- shift amounts are converted to `u32`, `textureDimensions` and friends back to
  `i32`;
- `mod` on floats is emitted as `a - b * floor(a / b)` (`%` truncates in WGSL);
- infinity and NaN, which WGSL rejects as constant expressions, come from
  helper functions;
- functions WGSL lacks (`inverse`, `cbrt`, `isNaN`, `isInfinity`, matrix
  resizing, ...) are emitted as helper functions at the end of the module.

Texture methods are translated per method (`Sample`, `SampleLevel`,
`SampleGrad`, `SampleOffset`, bias, `Gather`, `Read`, `Size`, `MipMapLevels`,
shadow comparison, array layers).

`[<WGSLIntrinsic("fn({0}, {1})")>]` on a function inlines a WGSL expression,
like `GLSLIntrinsic` does for GLSL.

## Matrix Convention

Aardvark matrices are row-major and are uploaded unchanged, so the WGSL matrix
is the transpose of the FShade one: an `M34f` (3 rows, 4 columns) is a
`mat3x4<f32>` and `M44f` is byte-compatible with `mat4x4<f32>`. The backend
compensates in the code: `m * v` is emitted as `v * m`, matrix products swap
their operands, `m.[r, c]` is `m[r][c]`, `FromRows` is the WGSL constructor and
`FromCols` adds a `transpose`.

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

Everything else is a `@location(n)` varying. Vertex input and fragment output
locations are assigned in declaration order (outputs honour
`ParameterDecoration.Slot`). `PointSize` is dropped (WebGPU points are always
one pixel); `ClipDistance`, `PrimitiveId`, `Layer` and `ViewportIndex` are
rejected.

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

Rejected with `WGSLUnsupportedException`:

- Geometry, tessellation and raytracing stages (not part of WebGPU).
- 8/16/64-bit numeric types, `double`.
- Atomics (`Atomic.*`), storage images (`Image2d<...>`), `Debug.Printf`.
- Arrays of samplers; sampling integer textures; sampler kinds without a WGSL
  texture type.
- Uniform arrays with a non-16-byte element stride.
- Writable storage buffers used by a vertex shader.
- Matrices and booleans as varyings.

`EffectConfig` output slots have to be supplied by the caller, exactly like for
the GLSL backend.

## Validation

`src/Tests/FShade.WGSL.Tests` validates every generated module with Dawn
(Tint), the implementation Chromium ships. `WGSLValidator` (`Validator.fs`)
keeps one Node process running (`validator/validate.mjs`, npm package
`webgpu`, Dawn's null backend, so no GPU is needed) and for each shader

1. creates the shader module and collects the compilation messages,
2. creates the render or compute pipeline, which also checks that the stages
   fit together (varying locations and types, bindings, workgroup size).

```bash
dotnet test src/Tests/FShade.WGSL.Tests/FShade.WGSL.Tests.fsproj
```

Node.js and npm are required; the first run installs the validator with
`npm ci`. `FSHADE_WGSL_VALIDATOR=off` skips validation.

- `WGSL.shouldCompile` / `WGSL.shouldCompileCompute` (`TestUtilities.fs`):
  compile and validate.
- `WGSL.shouldBeUnsupported` / `WGSL.shouldBeUnsupportedCompute`: the backend
  must reject the shader with `WGSLUnsupportedException`.
- `Regressions.fs`: shaders the first version of the backend got wrong.
- The other test files are independent copies of the GLSL tests (32-bit types
  only), validated with Dawn instead of glslang.

**Source Files:**
- `src/Libs/FShade.WGSL/Keywords.fs` (reserved words, identifier mangling, `WGSLUnsupportedException`)
- `src/Libs/FShade.WGSL/Types.fs` (`WGSLType`, layout, interface records)
- `src/Libs/FShade.WGSL/Intrinsics.fs` (.NET method -> WGSL operation table, sampler types)
- `src/Libs/FShade.WGSL/Assembler.fs` (bindings, statements, expressions, entries)
- `src/Libs/FShade.WGSL/Backends.fs` (`WGSLBackend`, `wgsl`, `ModuleCompiler.compileWGSL`)
- `src/Tests/FShade.WGSL.Tests/` (tests, Dawn validator)
