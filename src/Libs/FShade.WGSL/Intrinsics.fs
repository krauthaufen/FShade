namespace FShade.WGSL

open System
open System.Reflection

open Aardvark.Base

open FShade
open FShade.Imperative

/// Tag of the intrinsic that represents a method of one of FShade's sampler
/// types (`Sample`, `SampleLevel`, `Read`, `Size`, ...).
type WGSLTextureCall =
    {
        /// name of the sampler method
        name    : string
        texture : WGSLTextureType
    }

/// The intrinsics of the WGSL backend.
///
/// Functions are identified by the *operation* they perform (`pow`, `clamp`,
/// `mix`, ...), no matter which overload is called: the assembler looks at
/// the argument types and emits the conversions WGSL needs (WGSL has no
/// implicit conversions and no scalar/vector overloads).
module internal Intrinsics =
    open MethodTable

    let private op (name : string) = CIntrinsic.simple name

    /// An operation whose arguments are passed in a different order.
    let private opArgs (name : string) (order : list<int>) = CIntrinsic.custom name order

    [<return: Struct>]
    let (|IntrinsicFunction|_|) : MethodInfo -> ValueOption<CIntrinsic> =
        MethodTable.ofList [
            op "degrees", [
                exactly <@ Conversion.DegreesFromRadians : float32 -> _ @>
                exactly <@ Conversion.DegreesFromRadians : V2f -> _ @>
                exactly <@ Conversion.DegreesFromRadians : V3f -> _ @>
                exactly <@ Conversion.DegreesFromRadians : V4f -> _ @>
                generic <@ degrees : float -> _ @>
            ]

            op "radians", [
                exactly <@ Conversion.RadiansFromDegrees : float32 -> _ @>
                exactly <@ Conversion.RadiansFromDegrees : V2f -> _ @>
                exactly <@ Conversion.RadiansFromDegrees : V3f -> _ @>
                exactly <@ Conversion.RadiansFromDegrees : V4f -> _ @>
                generic <@ radians : float -> _ @>
            ]

            op "sin", [
                exactly <@ Fun.Sin : float32 -> float32 @>
                exactly <@ Fun.Sin : V2f -> V2f @>
                exactly <@ Fun.Sin : V3f -> V3f @>
                exactly <@ Fun.Sin : V4f -> V4f @>
                generic <@ sin @>
            ]

            op "cos", [
                exactly <@ Fun.Cos : float32 -> float32 @>
                exactly <@ Fun.Cos : V2f -> V2f @>
                exactly <@ Fun.Cos : V3f -> V3f @>
                exactly <@ Fun.Cos : V4f -> V4f @>
                generic <@ cos @>
            ]

            op "tan", [
                exactly <@ Fun.Tan : float32 -> float32 @>
                exactly <@ Fun.Tan : V2f -> V2f @>
                exactly <@ Fun.Tan : V3f -> V3f @>
                exactly <@ Fun.Tan : V4f -> V4f @>
                generic <@ tan @>
            ]

            op "asin", [
                exactly <@ Fun.Asin : float32 -> float32 @>
                exactly <@ Fun.Asin : V2f -> V2f @>
                exactly <@ Fun.Asin : V3f -> V3f @>
                exactly <@ Fun.Asin : V4f -> V4f @>
                generic <@ asin @>
            ]

            op "acos", [
                exactly <@ Fun.Acos : float32 -> float32 @>
                exactly <@ Fun.Acos : V2f -> V2f @>
                exactly <@ Fun.Acos : V3f -> V3f @>
                exactly <@ Fun.Acos : V4f -> V4f @>
                generic <@ acos @>
            ]

            op "atan", [
                exactly <@ Fun.Atan : float32 -> float32 @>
                exactly <@ Fun.Atan : V2f -> V2f @>
                exactly <@ Fun.Atan : V3f -> V3f @>
                exactly <@ Fun.Atan : V4f -> V4f @>
                generic <@ atan @>

                exactly <@ Fun.Atan2 : float32 * float32 -> float32 @>
                exactly <@ Fun.Atan2 : V2f * V2f -> V2f @>
                exactly <@ Fun.Atan2 : V3f * V3f -> V3f @>
                exactly <@ Fun.Atan2 : V4f * V4f -> V4f @>
                generic <@ atan2 @>
            ]

            op "sinh", [
                exactly <@ Fun.Sinh : float32 -> float32 @>
                exactly <@ Fun.Sinh : V2f -> V2f @>
                exactly <@ Fun.Sinh : V3f -> V3f @>
                exactly <@ Fun.Sinh : V4f -> V4f @>
                generic <@ sinh @>
            ]

            op "cosh", [
                exactly <@ Fun.Cosh : float32 -> float32 @>
                exactly <@ Fun.Cosh : V2f -> V2f @>
                exactly <@ Fun.Cosh : V3f -> V3f @>
                exactly <@ Fun.Cosh : V4f -> V4f @>
                generic <@ cosh @>
            ]

            op "tanh", [
                exactly <@ Fun.Tanh : float32 -> float32 @>
                exactly <@ Fun.Tanh : V2f -> V2f @>
                exactly <@ Fun.Tanh : V3f -> V3f @>
                exactly <@ Fun.Tanh : V4f -> V4f @>
                generic <@ tanh @>
            ]

            op "asinh", [
                exactly <@ Fun.Asinh : float32 -> float32 @>
                exactly <@ Fun.Asinh : V2f -> V2f @>
                exactly <@ Fun.Asinh : V3f -> V3f @>
                exactly <@ Fun.Asinh : V4f -> V4f @>
                generic <@ asinh : float -> float @>
            ]

            op "acosh", [
                exactly <@ Fun.Acosh : float32 -> float32 @>
                exactly <@ Fun.Acosh : V2f -> V2f @>
                exactly <@ Fun.Acosh : V3f -> V3f @>
                generic <@ acosh : float -> float @>
            ]

            op "atanh", [
                exactly <@ Fun.Atanh : float32 -> float32 @>
                exactly <@ Fun.Atanh : V2f -> V2f @>
                exactly <@ Fun.Atanh : V3f -> V3f @>
                exactly <@ Fun.Atanh : V4f -> V4f @>
                generic <@ atanh : float -> float @>
            ]

            op "pow", [
                exactly <@ Fun.Pow : float32 * float32 -> float32 @>
                exactly <@ Fun.Pow : int8    * float32 -> float32 @>
                exactly <@ Fun.Pow : int16   * float32 -> float32 @>
                exactly <@ Fun.Pow : int32   * float32 -> float32 @>
                exactly <@ Fun.Pow : uint8   * float32 -> float32 @>
                exactly <@ Fun.Pow : uint16  * float32 -> float32 @>
                exactly <@ Fun.Pow : uint32  * float32 -> float32 @>

                exactly <@ Fun.Pow : V2i * V2f -> V2f @>
                exactly <@ Fun.Pow : V3i * V3f -> V3f @>
                exactly <@ Fun.Pow : V4i * V4f -> V4f @>

                exactly <@ Fun.Pow : V2ui * V2f -> V2f @>
                exactly <@ Fun.Pow : V3ui * V3f -> V3f @>
                exactly <@ Fun.Pow : V4ui * V4f -> V4f @>

                exactly <@ Fun.Pow : V2f * V2f -> V2f @>
                exactly <@ Fun.Pow : V3f * V3f -> V3f @>
                exactly <@ Fun.Pow : V4f * V4f -> V4f @>

                generic <@ Operators.( ** ) : float -> float -> float @>
                generic <@ ( ** ) : float -> float -> float @>
                generic <@ pow : float -> float -> float @>

                exactly <@ Fun.Pown : float32 * int32  -> float32 @>

                exactly <@ Fun.Pown : V2f * V2i  -> V2f @>
                exactly <@ Fun.Pown : V3f * V3i  -> V3f @>
                exactly <@ Fun.Pown : V4f * V4i  -> V4f @>

                exactly <@ pown : float32 -> int32 -> float32 @>

                exactly <@ pown : V2f -> V2i -> V2f @>
                exactly <@ pown : V3f -> V3i -> V3f @>
                exactly <@ pown : V4f -> V4i -> V4f @>

                exactly <@ Fun.Pown : int8 * int8  -> int8 @>
                exactly <@ Fun.Pown : int8 * int32 -> int8 @>
                exactly <@ pown : int8 -> int8  -> int8 @>
                exactly <@ pown : int8 -> int32 -> int8 @>

                exactly <@ Fun.Pown : uint8 * uint8 -> uint8 @>
                exactly <@ Fun.Pown : uint8 * int32 -> uint8 @>
                exactly <@ pown : uint8 -> uint8 -> uint8 @>
                exactly <@ pown : uint8 -> int32 -> uint8 @>

                exactly <@ Fun.Pown : int16 * int16 -> int16 @>
                exactly <@ Fun.Pown : int16 * int32 -> int16 @>
                exactly <@ pown : int16 -> int16 -> int16 @>
                exactly <@ pown : int16 -> int32 -> int16 @>

                exactly <@ Fun.Pown : uint16 * uint16 -> uint16 @>
                exactly <@ Fun.Pown : uint16 * int32  -> uint16 @>
                exactly <@ pown : uint16 -> uint16 -> uint16 @>
                exactly <@ pown : uint16 -> int32  -> uint16 @>

                exactly <@ Fun.Pown : int32 * int32 -> int32 @>
                exactly <@ pown : int32 -> int32 -> int32 @>

                exactly <@ Fun.Pown : uint32 * uint32 -> uint32 @>
                exactly <@ Fun.Pown : uint32 * int32  -> uint32 @>
                exactly <@ pown : uint32 -> uint32 -> uint32 @>
                exactly <@ pown : uint32 -> int32  -> uint32 @>

                exactly <@ Fun.Pown : V2i * V2i -> V2i @>
                exactly <@ pown : V2i -> V2i -> V2i @>

                exactly <@ Fun.Pown : V3i * V3i -> V3i @>
                exactly <@ pown : V3i -> V3i -> V3i @>

                exactly <@ Fun.Pown : V4i * V4i -> V4i @>
                exactly <@ pown : V4i -> V4i -> V4i @>

                exactly <@ Fun.Pown : V2ui * V2ui -> V2ui @>
                exactly <@ Fun.Pown : V2ui * V2i  -> V2ui @>
                exactly <@ pown : V2ui -> V2ui -> V2ui @>
                exactly <@ pown : V2ui -> V2i  -> V2ui @>

                exactly <@ Fun.Pown : V3ui * V3ui -> V3ui @>
                exactly <@ Fun.Pown : V3ui * V3i  -> V3ui @>
                exactly <@ pown : V3ui -> V3ui -> V3ui @>
                exactly <@ pown : V3ui -> V3i  -> V3ui @>

                exactly <@ Fun.Pown : V4ui * V4ui -> V4ui @>
                exactly <@ Fun.Pown : V4ui * V4i  -> V4ui @>
                exactly <@ pown : V4ui -> V4ui -> V4ui @>
                exactly <@ pown : V4ui -> V4i  -> V4ui @>

                exactly <@ Fun.Pow : V2f  * float32 -> V2f @>
                exactly <@ Fun.Pow : V2i  * float32 -> V2f @>
                exactly <@ Fun.Pow : V2ui * float32 -> V2f @>

                exactly <@ Fun.Pown : V2f * int32 -> V2f @>

                exactly <@ pow    : V2f -> float32 -> V2f @>
                exactly <@ ( ** ) : V2f -> float32 -> V2f @>

                exactly <@ pown : V2f  -> int32  -> V2f @>

                exactly <@ Fun.Pown : V2i *  int32 -> V2i @>
                exactly <@ pown     : V2i -> int32 -> V2i @>

                exactly <@ Fun.Pown : V2ui *  int32  -> V2ui @>
                exactly <@ Fun.Pown : V2ui *  uint32 -> V2ui @>
                exactly <@ pown     : V2ui -> uint32 -> V2ui @>
                exactly <@ pown     : V2ui -> int32  -> V2ui @>

                exactly <@ Fun.Pow : V3f  * float32 -> V3f @>
                exactly <@ Fun.Pow : V3i  * float32 -> V3f @>
                exactly <@ Fun.Pow : V3ui * float32 -> V3f @>

                exactly <@ Fun.Pown : V3f * int32 -> V3f @>

                exactly <@ pow    : V3f -> float32 -> V3f @>
                exactly <@ ( ** ) : V3f -> float32 -> V3f @>

                exactly <@ pown : V3f  -> int32  -> V3f @>

                exactly <@ Fun.Pown : V3i *  int32 -> V3i @>
                exactly <@ pown     : V3i -> int32 -> V3i @>

                exactly <@ Fun.Pown : V3ui *  int32  -> V3ui @>
                exactly <@ Fun.Pown : V3ui *  uint32 -> V3ui @>
                exactly <@ pown     : V3ui -> uint32 -> V3ui @>
                exactly <@ pown     : V3ui -> int32  -> V3ui @>

                exactly <@ Fun.Pow : V4f  * float32 -> V4f @>
                exactly <@ Fun.Pow : V4i  * float32 -> V4f @>
                exactly <@ Fun.Pow : V4ui * float32 -> V4f @>

                exactly <@ Fun.Pown : V4f * int32 -> V4f @>

                exactly <@ pow    : V4f -> float32 -> V4f @>
                exactly <@ ( ** ) : V4f -> float32 -> V4f @>

                exactly <@ pown : V4f  -> int32  -> V4f @>

                exactly <@ Fun.Pown : V4i *  int32 -> V4i @>
                exactly <@ pown     : V4i -> int32 -> V4i @>

                exactly <@ Fun.Pown : V4ui *  int32  -> V4ui @>
                exactly <@ Fun.Pown : V4ui *  uint32 -> V4ui @>
                exactly <@ pown     : V4ui -> uint32 -> V4ui @>
                exactly <@ pown     : V4ui -> int32  -> V4ui @>

                exactly <@ Fun.Pow : float32 * V2f -> V2f @>
                exactly <@ Fun.Pow : int32   * V2f -> V2f @>
                exactly <@ Fun.Pow : uint32  * V2f -> V2f @>

                exactly <@ Fun.Pown : float32 * V2i -> V2f @>

                exactly <@ Fun.Pown : int32 * V2i  -> V2i @>

                exactly <@ Fun.Pown : uint32 * V2i  -> V2ui @>
                exactly <@ Fun.Pown : uint32 * V2ui -> V2ui @>

                exactly <@ Fun.Pow : float32 * V3f -> V3f @>
                exactly <@ Fun.Pow : int32   * V3f -> V3f @>
                exactly <@ Fun.Pow : uint32  * V3f -> V3f @>

                exactly <@ Fun.Pown : float32 * V3i -> V3f @>

                exactly <@ Fun.Pown : int32 * V3i  -> V3i @>

                exactly <@ Fun.Pown : uint32 * V3i  -> V3ui @>
                exactly <@ Fun.Pown : uint32 * V3ui -> V3ui @>

                exactly <@ Fun.Pow : float32 * V4f -> V4f @>
                exactly <@ Fun.Pow : int32   * V4f -> V4f @>
                exactly <@ Fun.Pow : uint32  * V4f -> V4f @>

                exactly <@ Fun.Pown : float32 * V4i -> V4f @>

                exactly <@ Fun.Pown : int32 * V4i  -> V4i @>

                exactly <@ Fun.Pown : uint32 * V4i  -> V4ui @>
                exactly <@ Fun.Pown : uint32 * V4ui -> V4ui @>
            ]

            op "exp2", [
                exactly <@ Fun.PowerOfTwo : float32 -> float32 @>
                exactly <@ Fun.PowerOfTwo : V2f -> V2f @>
                exactly <@ Fun.PowerOfTwo : V3f -> V3f @>
                exactly <@ Fun.PowerOfTwo : V4f -> V4f @>
                generic <@ exp2 : float -> float @>
            ]

            op "exp", [
                exactly <@ Fun.Exp : float32 -> float32 @>
                exactly <@ Fun.Exp : V2f -> V2f @>
                exactly <@ Fun.Exp : V3f -> V3f @>
                exactly <@ Fun.Exp : V4f -> V4f @>
                generic <@ exp @>

                exactly <@ Fun.Exp : int8   -> float @>
                exactly <@ Fun.Exp : int16  -> float @>
                exactly <@ Fun.Exp : int32  -> float @>
                exactly <@ Fun.Exp : uint8  -> float @>
                exactly <@ Fun.Exp : uint16 -> float @>
                exactly <@ Fun.Exp : uint32 -> float @>

                exactly <@ Fun.Exp : V2i  -> V2d @>
                exactly <@ Fun.Exp : V2ui -> V2d @>

                exactly <@ Fun.Exp : V3i  -> V3d @>
                exactly <@ Fun.Exp : V3ui -> V3d @>

                exactly <@ Fun.Exp : V4i  -> V4d @>
                exactly <@ Fun.Exp : V4ui -> V4d @>
            ]

            op "log", [
                exactly <@ Fun.Log : float32 -> float32 @>
                exactly <@ Fun.Log : V2f -> V2f @>
                exactly <@ Fun.Log : V3f -> V3f @>
                exactly <@ Fun.Log : V4f -> V4f @>
                generic <@ log @>

                exactly <@ Fun.Log : int8   -> float @>
                exactly <@ Fun.Log : int16  -> float @>
                exactly <@ Fun.Log : int32  -> float @>
                exactly <@ Fun.Log : uint8  -> float @>
                exactly <@ Fun.Log : uint16 -> float @>
                exactly <@ Fun.Log : uint32 -> float @>

                exactly <@ Fun.Log : V2i  -> V2d @>
                exactly <@ Fun.Log : V2ui -> V2d @>

                exactly <@ Fun.Log : V3i  -> V3d @>
                exactly <@ Fun.Log : V3ui -> V3d @>

                exactly <@ Fun.Log : V4i  -> V4d @>
                exactly <@ Fun.Log : V4ui -> V4d @>
            ]

            op "log2", [
                exactly <@ Fun.Log2 : float32 -> float32 @>
                exactly <@ Fun.Log2 : V2f -> V2f @>
                exactly <@ Fun.Log2 : V3f -> V3f @>
                exactly <@ Fun.Log2 : V4f -> V4f @>
                generic <@ log2 : float -> float @>

                exactly <@ Fun.Log2 : int8   -> float @>
                exactly <@ Fun.Log2 : int16  -> float @>
                exactly <@ Fun.Log2 : int32  -> float @>
                exactly <@ Fun.Log2 : uint8  -> float @>
                exactly <@ Fun.Log2 : uint16 -> float @>
                exactly <@ Fun.Log2 : uint32 -> float @>

                exactly <@ Fun.Log2 : V2i  -> V2d @>
                exactly <@ Fun.Log2 : V2ui -> V2d @>

                exactly <@ Fun.Log2 : V3i  -> V3d @>
                exactly <@ Fun.Log2 : V3ui -> V3d @>

                exactly <@ Fun.Log2 : V4i  -> V4d @>
                exactly <@ Fun.Log2 : V4ui -> V4d @>
            ]

            op "sqrt", [
                exactly <@ Math.Sqrt @>
                exactly <@ Fun.Sqrt : float32 -> float32 @>
                exactly <@ Fun.Sqrt : float   -> float @>
                exactly <@ Fun.Sqrt : V2f -> V2f @>
                exactly <@ Fun.Sqrt : V3f -> V3f @>
                exactly <@ Fun.Sqrt : V4f -> V4f @>
                exactly <@ Fun.Sqrt : V2d -> V2d @>
                exactly <@ Fun.Sqrt : V3d -> V3d @>
                exactly <@ Fun.Sqrt : V4d -> V4d @>
                generic <@ sqrt @>

                exactly <@ Fun.Sqrt : int8   -> float @>
                exactly <@ Fun.Sqrt : int16  -> float @>
                exactly <@ Fun.Sqrt : int32  -> float @>
                exactly <@ Fun.Sqrt : int64  -> float @>
                exactly <@ Fun.Sqrt : uint8  -> float @>
                exactly <@ Fun.Sqrt : uint16 -> float @>
                exactly <@ Fun.Sqrt : uint32 -> float @>
                exactly <@ Fun.Sqrt : uint64 -> float @>

                exactly <@ Fun.Sqrt : V2i  -> V2d @>
                exactly <@ Fun.Sqrt : V2ui -> V2d @>
                exactly <@ Fun.Sqrt : V2l  -> V2d @>

                exactly <@ Fun.Sqrt : V3i  -> V3d @>
                exactly <@ Fun.Sqrt : V3ui -> V3d @>
                exactly <@ Fun.Sqrt : V3l  -> V3d @>

                exactly <@ Fun.Sqrt : V4i  -> V4d @>
                exactly <@ Fun.Sqrt : V4ui -> V4d @>
                exactly <@ Fun.Sqrt : V4l  -> V4d @>
            ]

            op "cbrt", [
                exactly <@ Fun.Cbrt : float32 -> _ @>
                exactly <@ cbrt     : float32 -> _ @>

                exactly <@ Fun.Cbrt : int8    -> _ @>
                exactly <@ Fun.Cbrt : int16   -> _ @>
                exactly <@ Fun.Cbrt : int32   -> _ @>
                exactly <@ Fun.Cbrt : uint8   -> _ @>
                exactly <@ Fun.Cbrt : uint16  -> _ @>
                exactly <@ Fun.Cbrt : uint32  -> _ @>

                exactly <@ Fun.Cbrt : V2f -> _ @>
                exactly <@ cbrt     : V2f -> _ @>

                exactly <@ Fun.Cbrt : V2i  -> _ @>
                exactly <@ Fun.Cbrt : V2ui -> _ @>

                exactly <@ Fun.Cbrt : V3f -> _ @>
                exactly <@ cbrt     : V3f -> _ @>

                exactly <@ Fun.Cbrt : V3i  -> _ @>
                exactly <@ Fun.Cbrt : V3ui -> _ @>

                exactly <@ Fun.Cbrt : V4f -> _ @>
                exactly <@ cbrt     : V4f -> _ @>

                exactly <@ Fun.Cbrt : V4i  -> _ @>
                exactly <@ Fun.Cbrt : V4ui -> _ @>
            ]

            op "abs", [
                exactly <@ Math.Abs : float32 -> _ @>
                exactly <@ Math.Abs : float -> _ @>

                exactly <@ Fun.Abs : float32 -> _ @>
                exactly <@ Fun.Abs : float -> _ @>

                exactly <@ fun (v : float32) -> v.Abs() @>
                exactly <@ fun (v : float) -> v.Abs() @>

                exactly <@ fun (v : V2f) -> v.Abs() @>
                exactly <@ fun (v : V3f) -> v.Abs() @>
                exactly <@ fun (v : V4f) -> v.Abs() @>
                exactly <@ fun (v : V2d) -> v.Abs() @>
                exactly <@ fun (v : V3d) -> v.Abs() @>
                exactly <@ fun (v : V4d) -> v.Abs() @>

                generic <@ abs @>
            ]

            op "sign", [
                exactly <@ Math.Sign : int8 -> _ @>
                exactly <@ Math.Sign : int16 -> _ @>
                exactly <@ Math.Sign : int32 -> _ @>
                exactly <@ Math.Sign : int64 -> _ @>
                exactly <@ Math.Sign : float32 -> _ @>
                exactly <@ Math.Sign : float -> _ @>

                exactly <@ Fun.Sign : int8 -> _ @>
                exactly <@ Fun.Sign : int16 -> _ @>
                exactly <@ Fun.Sign : int32 -> _ @>
                exactly <@ Fun.Sign : int64 -> _ @>
                exactly <@ Fun.Sign : float32 -> _ @>
                exactly <@ Fun.Sign : float -> _ @>

                exactly <@ Fun.Signumi : int8 -> _ @>
                exactly <@ Fun.Signumi : int16 -> _ @>
                exactly <@ Fun.Signumi : int32 -> _ @>
                exactly <@ Fun.Signumi : int64 -> _ @>
                exactly <@ Fun.Signumi : float32 -> _ @>
                exactly <@ Fun.Signumi : float -> _ @>

                exactly <@ fun (v : int8) -> v.Sign() @>
                exactly <@ fun (v : int16) -> v.Sign() @>
                exactly <@ fun (v : int32) -> v.Sign() @>
                exactly <@ fun (v : int64) -> v.Sign() @>
                exactly <@ fun (v : float32) -> v.Sign() @>
                exactly <@ fun (v : float) -> v.Sign() @>

                generic <@ sign @>
                generic <@ signumi : int -> _ @>

                exactly <@ Fun.Sign     : V2f -> _ @>
                exactly <@ Fun.Sign     : V2d -> _ @>
                exactly <@ Fun.Sign     : V2i -> _ @>
                exactly <@ Fun.Sign     : V2l -> _ @>

                exactly <@ Fun.Signumi  : V2f -> _ @>
                exactly <@ Fun.Signumi  : V2d -> _ @>
                exactly <@ Fun.Signumi  : V2i -> _ @>
                exactly <@ Fun.Signumi  : V2l -> _ @>

                exactly <@ signumi      : V2f -> _ @>
                exactly <@ signumi      : V2d -> _ @>
                exactly <@ signumi      : V2i -> _ @>
                exactly <@ signumi      : V2l -> _ @>

                exactly <@ Fun.Sign     : V3f -> _ @>
                exactly <@ Fun.Sign     : V3d -> _ @>
                exactly <@ Fun.Sign     : V3i -> _ @>
                exactly <@ Fun.Sign     : V3l -> _ @>

                exactly <@ Fun.Signumi  : V3f -> _ @>
                exactly <@ Fun.Signumi  : V3d -> _ @>
                exactly <@ Fun.Signumi  : V3i -> _ @>
                exactly <@ Fun.Signumi  : V3l -> _ @>

                exactly <@ signumi      : V3f -> _ @>
                exactly <@ signumi      : V3d -> _ @>
                exactly <@ signumi      : V3i -> _ @>
                exactly <@ signumi      : V3l -> _ @>

                exactly <@ Fun.Sign     : V4f -> _ @>
                exactly <@ Fun.Sign     : V4d -> _ @>
                exactly <@ Fun.Sign     : V4i -> _ @>
                exactly <@ Fun.Sign     : V4l -> _ @>

                exactly <@ Fun.Signumi  : V4f -> _ @>
                exactly <@ Fun.Signumi  : V4d -> _ @>
                exactly <@ Fun.Signumi  : V4i -> _ @>
                exactly <@ Fun.Signumi  : V4l -> _ @>

                exactly <@ signumi      : V4f -> _ @>
                exactly <@ signumi      : V4d -> _ @>
                exactly <@ signumi      : V4i -> _ @>
                exactly <@ signumi      : V4l -> _ @>

                exactly <@ Fun.Signum : int32 -> _ @>
                exactly <@ Fun.Signum : float32 -> _ @>
                exactly <@ Fun.Signum : float -> _ @>

                exactly <@ Fun.Signum : V2f -> _ @>
                exactly <@ Fun.Signum : V3f -> _ @>
                exactly <@ Fun.Signum : V4f -> _ @>
                exactly <@ Fun.Signum : V2d -> _ @>
                exactly <@ Fun.Signum : V3d -> _ @>
                exactly <@ Fun.Signum : V4d -> _ @>
                exactly <@ Fun.Signum : V2i -> _ @>
                exactly <@ Fun.Signum : V3i -> _ @>
                exactly <@ Fun.Signum : V4i -> _ @>
                generic <@ signum : V4d -> V4d @>

                exactly <@ Fun.Signum : int8 -> _ @>
                exactly <@ signum     : int8 -> _ @>

                exactly <@ Fun.Signum : int16 -> _ @>
                exactly <@ signum     : int16 -> _ @>

                exactly <@ Fun.Signum : int64 -> _ @>
                exactly <@ signum     : int64 -> _ @>

                exactly <@ Fun.Signum : V2l -> _ @>
                exactly <@ signum     : V2l -> _ @>

                exactly <@ Fun.Signum : V3l -> _ @>
                exactly <@ signum     : V3l -> _ @>

                exactly <@ Fun.Signum : V4l -> _ @>
                exactly <@ signum     : V4l -> _ @>
            ]

            op "floor", [
                exactly <@ Math.Floor : float -> _ @>
                exactly <@ Fun.Floor : float -> _ @>
                exactly <@ Fun.Floor : float32 -> _ @>
                exactly <@ Fun.Floor : V2f -> _ @>
                exactly <@ Fun.Floor : V2d -> _ @>
                exactly <@ Fun.Floor : V3f -> _ @>
                exactly <@ Fun.Floor : V3d -> _ @>
                exactly <@ Fun.Floor : V4f -> _ @>
                exactly <@ Fun.Floor : V4d -> _ @>
                generic <@ floor @>
            ]

            op "trunc", [
                exactly <@ Math.Truncate : float -> _ @>
                exactly <@ Fun.Truncate : float -> _ @>
                exactly <@ Fun.Truncate : float32 -> _ @>
                exactly <@ Fun.Truncate : V2f -> _ @>
                exactly <@ Fun.Truncate : V2d -> _ @>
                exactly <@ Fun.Truncate : V3f -> _ @>
                exactly <@ Fun.Truncate : V3d -> _ @>
                exactly <@ Fun.Truncate : V4f -> _ @>
                exactly <@ Fun.Truncate : V4d -> _ @>
                generic <@ truncate @>
            ]

            op "round", [
                exactly <@ Math.Round : float -> _ @>
                exactly <@ Fun.Round : float -> _ @>
                exactly <@ Fun.Round : float32 -> _ @>
                exactly <@ Fun.Round : V2f -> _ @>
                exactly <@ Fun.Round : V2d -> _ @>
                exactly <@ Fun.Round : V3f -> _ @>
                exactly <@ Fun.Round : V3d -> _ @>
                exactly <@ Fun.Round : V4f -> _ @>
                exactly <@ Fun.Round : V4d -> _ @>
                generic <@ round @>
            ]

            op "ceil", [
                exactly <@ Math.Ceiling : float -> _ @>
                exactly <@ Fun.Ceiling : float -> _ @>
                exactly <@ Fun.Ceiling : float32 -> _ @>
                exactly <@ Fun.Ceiling : V2f -> _ @>
                exactly <@ Fun.Ceiling : V2d -> _ @>
                exactly <@ Fun.Ceiling : V3f -> _ @>
                exactly <@ Fun.Ceiling : V3d -> _ @>
                exactly <@ Fun.Ceiling : V4f -> _ @>
                exactly <@ Fun.Ceiling : V4d -> _ @>
                generic <@ ceil @>
            ]

            op "fract", [
                exactly <@ Fun.Frac : float -> _ @>
                exactly <@ Fun.Frac : float32 -> _ @>
                exactly <@ Fun.Frac : V2f -> V2f @>
                exactly <@ Fun.Frac : V2d -> V2d @>
                exactly <@ Fun.Frac : V3f -> V3f @>
                exactly <@ Fun.Frac : V3d -> V3d @>
                exactly <@ Fun.Frac : V4f -> V4f @>
                exactly <@ Fun.Frac : V4d -> V4d @>
            ]

            op "min", [
                exactly <@ Math.Min : int32   * int32 -> _ @>
                exactly <@ Math.Min : uint32  * uint32 -> _ @>
                exactly <@ Math.Min : float32 * float32 -> _ @>
                exactly <@ Math.Min : float   * float -> _ @>

                exactly <@ Fun.Min : int32   * int32 -> _ @>
                exactly <@ Fun.Min : uint32  * uint32 -> _ @>
                exactly <@ Fun.Min : float32 * float32 -> _ @>
                exactly <@ Fun.Min : float   * float -> _ @>
                exactly <@ Fun.Min : V2i  * V2i  -> _ @>
                exactly <@ Fun.Min : V3i  * V3i  -> _ @>
                exactly <@ Fun.Min : V4i  * V4i  -> _ @>
                exactly <@ Fun.Min : V2ui * V2ui -> _ @>
                exactly <@ Fun.Min : V3ui * V3ui -> _ @>
                exactly <@ Fun.Min : V4ui * V4ui -> _ @>
                exactly <@ Fun.Min : V2f  * V2f  -> _ @>
                exactly <@ Fun.Min : V3f  * V3f  -> _ @>
                exactly <@ Fun.Min : V4f  * V4f  -> _ @>
                exactly <@ Fun.Min : V2d  * V2d  -> _ @>
                exactly <@ Fun.Min : V3d  * V3d  -> _ @>
                exactly <@ Fun.Min : V4d  * V4d  -> _ @>
                exactly <@ Fun.Min : V2i  * int32   -> _ @>
                exactly <@ Fun.Min : V3i  * int32   -> _ @>
                exactly <@ Fun.Min : V4i  * int32   -> _ @>
                exactly <@ Fun.Min : V2ui * uint32  -> _ @>
                exactly <@ Fun.Min : V3ui * uint32  -> _ @>
                exactly <@ Fun.Min : V4ui * uint32  -> _ @>
                exactly <@ Fun.Min : V2f  * float32 -> _ @>
                exactly <@ Fun.Min : V3f  * float32 -> _ @>
                exactly <@ Fun.Min : V4f  * float32 -> _ @>
                exactly <@ Fun.Min : V2d  * float   -> _ @>
                exactly <@ Fun.Min : V3d  * float   -> _ @>
                exactly <@ Fun.Min : V4d  * float   -> _ @>

                generic <@ Operators.min : int -> int -> int @>
                generic <@ min : int -> int -> int @>

                exactly <@ Math.Min : int8 * int8 -> _ @>
                exactly <@ Fun.Min  : int8 * int8 -> _ @>
                exactly <@ Fun.Min  : int8 * int8 -> _ @>
                exactly <@ Operators.min : int8 -> int8 -> _ @>
                exactly <@ min : int8 -> int8 -> _ @>

                exactly <@ Math.Min : uint8 * uint8 -> _ @>
                exactly <@ Fun.Min  : uint8 * uint8 -> _ @>
                exactly <@ Fun.Min  : uint8 * uint8 -> _ @>
                exactly <@ Operators.min : uint8 -> uint8 -> _ @>
                exactly <@ min : uint8 -> uint8 -> _ @>

                exactly <@ Math.Min : int16 * int16 -> _ @>
                exactly <@ Fun.Min  : int16 * int16 -> _ @>
                exactly <@ Fun.Min  : int16 * int16 -> _ @>
                exactly <@ Operators.min : int16 -> int16 -> _ @>
                exactly <@ min : int16 -> int16 -> _ @>

                exactly <@ Math.Min : uint16 * uint16 -> _ @>
                exactly <@ Fun.Min  : uint16 * uint16 -> _ @>
                exactly <@ Fun.Min  : uint16 * uint16 -> _ @>
                exactly <@ Operators.min : uint16 -> uint16 -> _ @>
                exactly <@ min : uint16 -> uint16 -> _ @>

                exactly <@ Math.Min : int64 * int64 -> _ @>
                exactly <@ Fun.Min  : int64 * int64 -> _ @>
                exactly <@ Fun.Min  : int64 * int64 -> _ @>
                exactly <@ Operators.min : int64 -> int64 -> _ @>
                exactly <@ min : int64 -> int64 -> _ @>

                exactly <@ Math.Min : uint64 * uint64 -> _ @>
                exactly <@ Fun.Min  : uint64 * uint64 -> _ @>
                exactly <@ Fun.Min  : uint64 * uint64 -> _ @>
                exactly <@ Operators.min : uint64 -> uint64 -> _ @>
                exactly <@ min : uint64 -> uint64 -> _ @>

                exactly <@ Fun.Min : V2l * V2l   -> _ @>
                exactly <@ Fun.Min : V2l * int64 -> _ @>
                exactly <@ min : V2l -> V2l -> _ @>

                exactly <@ Fun.Min : V3l * V3l   -> _ @>
                exactly <@ Fun.Min : V3l * int64 -> _ @>
                exactly <@ min : V3l -> V3l -> _ @>

                exactly <@ Fun.Min : V4l * V4l   -> _ @>
                exactly <@ Fun.Min : V4l * int64 -> _ @>
                exactly <@ min : V4l -> V4l -> _ @>
            ]

            opArgs "min" [1; 0], [
                exactly <@ Fun.Min : int32   * V2i  -> _ @>
                exactly <@ Fun.Min : int32   * V3i  -> _ @>
                exactly <@ Fun.Min : int32   * V4i  -> _ @>
                exactly <@ Fun.Min : uint32  * V2ui -> _ @>
                exactly <@ Fun.Min : uint32  * V3ui -> _ @>
                exactly <@ Fun.Min : uint32  * V4ui -> _ @>
                exactly <@ Fun.Min : float32 * V2f  -> _ @>
                exactly <@ Fun.Min : float32 * V3f  -> _ @>
                exactly <@ Fun.Min : float32 * V4f  -> _ @>
                exactly <@ Fun.Min : float   * V2d  -> _ @>
                exactly <@ Fun.Min : float   * V3d  -> _ @>
                exactly <@ Fun.Min : float   * V4d  -> _ @>
                exactly <@ min : int32   -> V2i  -> _ @>
                exactly <@ min : int32   -> V3i  -> _ @>
                exactly <@ min : int32   -> V4i  -> _ @>
                exactly <@ min : uint32  -> V2ui -> _ @>
                exactly <@ min : uint32  -> V3ui -> _ @>
                exactly <@ min : uint32  -> V4ui -> _ @>
                exactly <@ min : float32 -> V2f  -> _ @>
                exactly <@ min : float32 -> V3f  -> _ @>
                exactly <@ min : float32 -> V4f  -> _ @>
                exactly <@ min : float   -> V2d  -> _ @>
                exactly <@ min : float   -> V3d  -> _ @>
                exactly <@ min : float   -> V4d  -> _ @>

                exactly <@ Fun.Min : int64 * V2l -> _ @>
                exactly <@ min : int64 -> V2l -> _ @>

                exactly <@ Fun.Min : int64 * V3l -> _ @>
                exactly <@ min : int64 -> V3l -> _ @>

                exactly <@ Fun.Min : int64 * V4l -> _ @>
                exactly <@ min : int64 -> V4l -> _ @>
            ]

            op "max", [
                exactly <@ Math.Max : int32 * int32 -> _ @>
                exactly <@ Math.Max : uint32 * uint32 -> _ @>
                exactly <@ Math.Max : float32 * float32 -> _ @>
                exactly <@ Math.Max : float * float -> _ @>

                exactly <@ Fun.Max : int32   * int32 -> _ @>
                exactly <@ Fun.Max : uint32  * uint32 -> _ @>
                exactly <@ Fun.Max : float32 * float32 -> _ @>
                exactly <@ Fun.Max : float   * float -> _ @>
                exactly <@ Fun.Max : V2i  * V2i  -> _ @>
                exactly <@ Fun.Max : V3i  * V3i  -> _ @>
                exactly <@ Fun.Max : V4i  * V4i  -> _ @>
                exactly <@ Fun.Max : V2ui * V2ui -> _ @>
                exactly <@ Fun.Max : V3ui * V3ui -> _ @>
                exactly <@ Fun.Max : V4ui * V4ui -> _ @>
                exactly <@ Fun.Max : V2f  * V2f  -> _ @>
                exactly <@ Fun.Max : V3f  * V3f  -> _ @>
                exactly <@ Fun.Max : V4f  * V4f  -> _ @>
                exactly <@ Fun.Max : V2d  * V2d  -> _ @>
                exactly <@ Fun.Max : V3d  * V3d  -> _ @>
                exactly <@ Fun.Max : V4d  * V4d  -> _ @>
                exactly <@ Fun.Max : V2i  * int32   -> _ @>
                exactly <@ Fun.Max : V3i  * int32   -> _ @>
                exactly <@ Fun.Max : V4i  * int32   -> _ @>
                exactly <@ Fun.Max : V2ui * uint32  -> _ @>
                exactly <@ Fun.Max : V3ui * uint32  -> _ @>
                exactly <@ Fun.Max : V4ui * uint32  -> _ @>
                exactly <@ Fun.Max : V2f  * float32 -> _ @>
                exactly <@ Fun.Max : V3f  * float32 -> _ @>
                exactly <@ Fun.Max : V4f  * float32 -> _ @>
                exactly <@ Fun.Max : V2d  * float   -> _ @>
                exactly <@ Fun.Max : V3d  * float   -> _ @>
                exactly <@ Fun.Max : V4d  * float   -> _ @>

                generic <@ Operators.max : int -> int -> int @>
                generic <@ max : float -> float -> _ @>

                exactly <@ Math.Max : int8 * int8 -> _ @>
                exactly <@ Fun.Max  : int8 * int8 -> _ @>
                exactly <@ Fun.Max  : int8 * int8 -> _ @>
                exactly <@ Operators.max : int8 -> int8 -> _ @>
                exactly <@ max : int8 -> int8 -> _ @>

                exactly <@ Math.Max : uint8 * uint8 -> _ @>
                exactly <@ Fun.Max  : uint8 * uint8 -> _ @>
                exactly <@ Fun.Max  : uint8 * uint8 -> _ @>
                exactly <@ Operators.max : uint8 -> uint8 -> _ @>
                exactly <@ max : uint8 -> uint8 -> _ @>

                exactly <@ Math.Max : int16 * int16 -> _ @>
                exactly <@ Fun.Max  : int16 * int16 -> _ @>
                exactly <@ Fun.Max  : int16 * int16 -> _ @>
                exactly <@ Operators.max : int16 -> int16 -> _ @>
                exactly <@ max : int16 -> int16 -> _ @>

                exactly <@ Math.Max : uint16 * uint16 -> _ @>
                exactly <@ Fun.Max  : uint16 * uint16 -> _ @>
                exactly <@ Fun.Max  : uint16 * uint16 -> _ @>
                exactly <@ Operators.max : uint16 -> uint16 -> _ @>
                exactly <@ max : uint16 -> uint16 -> _ @>

                exactly <@ Math.Max : int64 * int64 -> _ @>
                exactly <@ Fun.Max  : int64 * int64 -> _ @>
                exactly <@ Fun.Max  : int64 * int64 -> _ @>
                exactly <@ Operators.max : int64 -> int64 -> _ @>
                exactly <@ max : int64 -> int64 -> _ @>

                exactly <@ Math.Max : uint64 * uint64 -> _ @>
                exactly <@ Fun.Max  : uint64 * uint64 -> _ @>
                exactly <@ Fun.Max  : uint64 * uint64 -> _ @>
                exactly <@ Operators.max : uint64 -> uint64 -> _ @>
                exactly <@ max : uint64 -> uint64 -> _ @>

                exactly <@ Fun.Max : V2l * V2l   -> _ @>
                exactly <@ Fun.Max : V2l * int64 -> _ @>
                exactly <@ max : V2l -> V2l -> _ @>

                exactly <@ Fun.Max : V3l * V3l   -> _ @>
                exactly <@ Fun.Max : V3l * int64 -> _ @>
                exactly <@ max : V3l -> V3l -> _ @>

                exactly <@ Fun.Max : V4l * V4l   -> _ @>
                exactly <@ Fun.Max : V4l * int64 -> _ @>
                exactly <@ max : V4l -> V4l -> _ @>
            ]

            opArgs "max" [1; 0], [
                exactly <@ Fun.Max : int32   * V2i  -> _ @>
                exactly <@ Fun.Max : int32   * V3i  -> _ @>
                exactly <@ Fun.Max : int32   * V4i  -> _ @>
                exactly <@ Fun.Max : uint32  * V2ui -> _ @>
                exactly <@ Fun.Max : uint32  * V3ui -> _ @>
                exactly <@ Fun.Max : uint32  * V4ui -> _ @>
                exactly <@ Fun.Max : float32 * V2f  -> _ @>
                exactly <@ Fun.Max : float32 * V3f  -> _ @>
                exactly <@ Fun.Max : float32 * V4f  -> _ @>
                exactly <@ Fun.Max : float   * V2d  -> _ @>
                exactly <@ Fun.Max : float   * V3d  -> _ @>
                exactly <@ Fun.Max : float   * V4d  -> _ @>
                exactly <@ max : int32   -> V2i  -> _ @>
                exactly <@ max : int32   -> V3i  -> _ @>
                exactly <@ max : int32   -> V4i  -> _ @>
                exactly <@ max : uint32  -> V2ui -> _ @>
                exactly <@ max : uint32  -> V3ui -> _ @>
                exactly <@ max : uint32  -> V4ui -> _ @>
                exactly <@ max : float32 -> V2f  -> _ @>
                exactly <@ max : float32 -> V3f  -> _ @>
                exactly <@ max : float32 -> V4f  -> _ @>
                exactly <@ max : float   -> V2d  -> _ @>
                exactly <@ max : float   -> V3d  -> _ @>
                exactly <@ max : float   -> V4d  -> _ @>

                exactly <@ Fun.Max : int64 * V2l -> _ @>
                exactly <@ max : int64 -> V2l -> _ @>

                exactly <@ Fun.Max : int64 * V3l -> _ @>
                exactly <@ max : int64 -> V3l -> _ @>

                exactly <@ Fun.Max : int64 * V4l -> _ @>
                exactly <@ max : int64 -> V4l -> _ @>
            ]

            opArgs "clamp" [2; 0; 1], [
                generic <@ clamp : float -> float -> float -> _ @>

                exactly <@ clamp : int8 -> int8 -> int8 -> _ @>

                exactly <@ clamp : uint8 -> uint8 -> uint8 -> _ @>

                exactly <@ clamp : int16 -> int16 -> int16 -> _ @>

                exactly <@ clamp : uint16 -> uint16 -> uint16 -> _ @>

                exactly <@ clamp : int64 -> int64 -> int64 -> _ @>

                exactly <@ clamp : uint64 -> uint64 -> uint64 -> _ @>

                exactly <@ clamp : float32 -> V2f -> V2f -> _ @>

                exactly <@ clamp : float32 -> V3f -> V3f -> _ @>

                exactly <@ clamp : float32 -> V4f -> V4f -> _ @>

                exactly <@ clamp : V2f -> float32 -> V2f -> _ @>

                exactly <@ clamp : V3f -> float32 -> V3f -> _ @>

                exactly <@ clamp : V4f -> float32 -> V4f -> _ @>

                exactly <@ clamp : float -> V2d -> V2d -> _ @>

                exactly <@ clamp : float -> V3d -> V3d -> _ @>

                exactly <@ clamp : float -> V4d -> V4d -> _ @>

                exactly <@ clamp : V2d -> float -> V2d -> _ @>

                exactly <@ clamp : V3d -> float -> V3d -> _ @>

                exactly <@ clamp : V4d -> float -> V4d -> _ @>

                exactly <@ clamp : int32 -> V2i -> V2i -> _ @>

                exactly <@ clamp : int32 -> V3i -> V3i -> _ @>

                exactly <@ clamp : int32 -> V4i -> V4i -> _ @>

                exactly <@ clamp : V2i -> int32 -> V2i -> _ @>

                exactly <@ clamp : V3i -> int32 -> V3i -> _ @>

                exactly <@ clamp : V4i -> int32 -> V4i -> _ @>

                exactly <@ clamp : V2l   -> V2l   -> V2l -> _ @>
                exactly <@ clamp : int64 -> int64 -> V2l -> _ @>

                exactly <@ clamp : V3l   -> V3l   -> V3l -> _ @>
                exactly <@ clamp : int64 -> int64 -> V3l -> _ @>

                exactly <@ clamp : V4l   -> V4l   -> V4l -> _ @>
                exactly <@ clamp : int64 -> int64 -> V4l -> _ @>

                exactly <@ clamp : int64 -> V2l -> V2l -> _ @>

                exactly <@ clamp : int64 -> V3l -> V3l -> _ @>

                exactly <@ clamp : int64 -> V4l -> V4l -> _ @>

                exactly <@ clamp : V2l -> int64 -> V2l -> _ @>

                exactly <@ clamp : V3l -> int64 -> V3l -> _ @>

                exactly <@ clamp : V4l -> int64 -> V4l -> _ @>
            ]

            op "clamp", [
                exactly <@ Fun.Clamp : int32   * int32   * int32 -> _ @>
                exactly <@ Fun.Clamp : uint32  * uint32  * uint32 -> _ @>
                exactly <@ Fun.Clamp : float32 * float32 * float32 -> _ @>
                exactly <@ Fun.Clamp : float   * float   * float -> _ @>

                exactly <@ Fun.Clamp : V2i * V2i     * V2i -> _ @>
                exactly <@ Fun.Clamp : V2ui * V2ui   * V2ui -> _ @>
                exactly <@ Fun.Clamp : V2f * V2f     * V2f -> _ @>
                exactly <@ Fun.Clamp : V2d * V2d     * V2d -> _ @>
                exactly <@ Fun.Clamp : V2i * int32   * int32 -> _ @>
                exactly <@ Fun.Clamp : V2ui * uint32   * uint32 -> _ @>
                exactly <@ Fun.Clamp : V2f * float32 * float32 -> _ @>
                exactly <@ Fun.Clamp : V2d * float   * float -> _ @>

                exactly <@ Fun.Clamp : V3i * V3i     * V3i -> _ @>
                exactly <@ Fun.Clamp : V3ui * V3ui   * V3ui -> _ @>
                exactly <@ Fun.Clamp : V3f * V3f     * V3f -> _ @>
                exactly <@ Fun.Clamp : V3d * V3d     * V3d -> _ @>
                exactly <@ Fun.Clamp : V3i * int32   * int32 -> _ @>
                exactly <@ Fun.Clamp : V3ui * uint32   * uint32 -> _ @>
                exactly <@ Fun.Clamp : V3f * float32 * float32 -> _ @>
                exactly <@ Fun.Clamp : V3d * float   * float -> _ @>

                exactly <@ Fun.Clamp : V4i * V4i     * V4i -> _ @>
                exactly <@ Fun.Clamp : V4ui * V4ui     * V4ui -> _ @>
                exactly <@ Fun.Clamp : V4f * V4f     * V4f -> _ @>
                exactly <@ Fun.Clamp : V4d * V4d     * V4d -> _ @>
                exactly <@ Fun.Clamp : V4i * int32   * int32 -> _ @>
                exactly <@ Fun.Clamp : V4ui * uint32   * uint32 -> _ @>
                exactly <@ Fun.Clamp : V4f * float32 * float32 -> _ @>
                exactly <@ Fun.Clamp : V4d * float   * float -> _ @>

                exactly <@ Fun.Clamp : int8 * int8 * int8 -> _ @>

                exactly <@ Fun.Clamp : uint8 * uint8 * uint8 -> _ @>

                exactly <@ Fun.Clamp : int16 * int16 * int16 -> _ @>

                exactly <@ Fun.Clamp : uint16 * uint16 * uint16 -> _ @>

                exactly <@ Fun.Clamp : int64 * int64 * int64 -> _ @>

                exactly <@ Fun.Clamp : uint64 * uint64 * uint64 -> _ @>

                exactly <@ Fun.Clamp : V2l * V2l   * V2l   -> _ @>
                exactly <@ Fun.Clamp : V2l * int64 * int64 -> _ @>

                exactly <@ Fun.Clamp : V3l * V3l   * V3l   -> _ @>
                exactly <@ Fun.Clamp : V3l * int64 * int64 -> _ @>

                exactly <@ Fun.Clamp : V4l * V4l   * V4l   -> _ @>
                exactly <@ Fun.Clamp : V4l * int64 * int64 -> _ @>
            ]

            op "saturate", [
                exactly <@ Fun.Saturate : int32 -> _ @>
                exactly <@ Fun.Saturate : uint32 -> _ @>
                exactly <@ Fun.Saturate : float32 -> _ @>
                exactly <@ Fun.Saturate : float -> _ @>
                exactly <@ Fun.Saturate : V2i -> _ @>
                exactly <@ Fun.Saturate : V3i -> _ @>
                exactly <@ Fun.Saturate : V4i -> _ @>
                exactly <@ Fun.Saturate : V2ui -> _ @>
                exactly <@ Fun.Saturate : V3ui -> _ @>
                exactly <@ Fun.Saturate : V4ui -> _ @>
                exactly <@ Fun.Saturate : V2f -> _ @>
                exactly <@ Fun.Saturate : V3f -> _ @>
                exactly <@ Fun.Saturate : V4f -> _ @>
                exactly <@ Fun.Saturate : V2d -> _ @>
                exactly <@ Fun.Saturate : V3d -> _ @>
                exactly <@ Fun.Saturate : V4d -> _ @>
                generic <@ saturate : V4d -> _ @>

                exactly <@ Fun.Saturate : int8 -> _ @>
                exactly <@ saturate     : int8 -> _ @>

                exactly <@ Fun.Saturate : uint8 -> _ @>
                exactly <@ saturate     : uint8 -> _ @>

                exactly <@ Fun.Saturate : int16 -> _ @>
                exactly <@ saturate     : int16 -> _ @>

                exactly <@ Fun.Saturate : uint16 -> _ @>
                exactly <@ saturate     : uint16 -> _ @>

                exactly <@ Fun.Saturate : int64 -> _ @>
                exactly <@ saturate     : int64 -> _ @>

                exactly <@ Fun.Saturate : uint64 -> _ @>
                exactly <@ saturate     : uint64 -> _ @>

                exactly <@ Fun.Saturate : V2l -> _ @>
                exactly <@ saturate     : V2l -> _ @>

                exactly <@ Fun.Saturate : V3l -> _ @>
                exactly <@ saturate     : V3l -> _ @>

                exactly <@ Fun.Saturate : V4l -> _ @>
                exactly <@ saturate     : V4l -> _ @>
            ]

            opArgs "step" [1; 0], [
                exactly <@ Fun.Step : float32 * float32 -> _ @>
                exactly <@ Fun.Step : float * float -> _ @>
                exactly <@ Fun.Step : V2f * V2f -> V2f @>
                exactly <@ Fun.Step : V2f * float32 -> V2f @>
                exactly <@ Fun.Step : V2d * V2d -> V2d @>
                exactly <@ Fun.Step : V2d * float -> V2d @>
                exactly <@ Fun.Step : V3f * V3f -> V3f @>
                exactly <@ Fun.Step : V3f * float32 -> V3f @>
                exactly <@ Fun.Step : V3d * V3d -> V3d @>
                exactly <@ Fun.Step : V3d * float -> V3d @>
                exactly <@ Fun.Step : V4f * V4f -> V4f @>
                exactly <@ Fun.Step : V4f * float32 -> V4f @>
                exactly <@ Fun.Step : V4d * V4d -> V4d @>
                exactly <@ Fun.Step : V4d * float -> V4d @>
            ]

            op "step", [
                generic <@ step : float -> float -> _ @>
            ]

            opArgs "smoothstep" [1; 2; 0], [
                exactly <@ Fun.Smoothstep : float32 * float32 * float32 -> _ @>
                exactly <@ Fun.Smoothstep : float * float * float -> _ @>
                exactly <@ Fun.Smoothstep : V2f * V2f * V2f -> V2f @>
                exactly <@ Fun.Smoothstep : V2f * float32 * float32 -> V2f @>
                exactly <@ Fun.Smoothstep : V2d * V2d * V2d -> V2d @>
                exactly <@ Fun.Smoothstep : V2d * float * float -> V2d @>
                exactly <@ Fun.Smoothstep : V3f * V3f * V3f -> V3f @>
                exactly <@ Fun.Smoothstep : V3f * float32 * float32 -> V3f @>
                exactly <@ Fun.Smoothstep : V3d * V3d * V3d -> V3d @>
                exactly <@ Fun.Smoothstep : V3d * float * float -> V3d @>
                exactly <@ Fun.Smoothstep : V4f * V4f * V4f -> V4f @>
                exactly <@ Fun.Smoothstep : V4f * float32 * float32 -> V4f @>
                exactly <@ Fun.Smoothstep : V4d * V4d * V4d -> V4d @>
                exactly <@ Fun.Smoothstep : V4d * float * float -> V4d @>
            ]

            op "smoothstep", [
                generic <@ smoothstep : float -> float -> V2d -> V2d @>
            ]

            opArgs "mix" [1; 2; 0], [
                exactly <@ Fun.Lerp : float32 * int8    * int8 -> _ @>
                exactly <@ Fun.Lerp : float   * int8    * int8 -> _ @>

                exactly <@ Fun.Lerp : float32 * int16   * int16 -> _ @>
                exactly <@ Fun.Lerp : float   * int16   * int16 -> _ @>

                exactly <@ Fun.Lerp : float32 * int32   * int32 -> _ @>
                exactly <@ Fun.Lerp : float   * int32   * int32 -> _ @>

                exactly <@ Fun.Lerp : float32 * int64   * int64 -> _ @>
                exactly <@ Fun.Lerp : float   * int64   * int64 -> _ @>

                exactly <@ Fun.Lerp : float32 * uint8    * uint8 -> _ @>
                exactly <@ Fun.Lerp : float   * uint8    * uint8 -> _ @>

                exactly <@ Fun.Lerp : float32 * uint16   * uint16 -> _ @>
                exactly <@ Fun.Lerp : float   * uint16   * uint16 -> _ @>

                exactly <@ Fun.Lerp : float32 * uint32   * uint32 -> _ @>
                exactly <@ Fun.Lerp : float   * uint32   * uint32 -> _ @>

                exactly <@ Fun.Lerp : float32 * uint64   * uint64 -> _ @>
                exactly <@ Fun.Lerp : float   * uint64   * uint64 -> _ @>

                exactly <@ Fun.Lerp : float32 * V2i * V2i -> _ @>
                exactly <@ Fun.Lerp : float * V2i * V2i -> _ @>
                exactly <@ Fun.Lerp : V2f * V2i * V2i -> _ @>
                exactly <@ Fun.Lerp : V2d * V2i * V2i -> _ @>

                exactly <@ Fun.Lerp : float32 * V3i * V3i -> _ @>
                exactly <@ Fun.Lerp : float * V3i * V3i -> _ @>
                exactly <@ Fun.Lerp : V3f * V3i * V3i -> _ @>
                exactly <@ Fun.Lerp : V3d * V3i * V3i -> _ @>

                exactly <@ Fun.Lerp : float32 * V4i * V4i -> _ @>
                exactly <@ Fun.Lerp : float * V4i * V4i -> _ @>
                exactly <@ Fun.Lerp : V4f * V4i * V4i -> _ @>
                exactly <@ Fun.Lerp : V4d * V4i * V4i -> _ @>

                exactly <@ Fun.Lerp : float32 * V2l * V2l -> _ @>
                exactly <@ Fun.Lerp : float * V2l * V2l -> _ @>
                exactly <@ Fun.Lerp : V2f * V2l * V2l -> _ @>
                exactly <@ Fun.Lerp : V2d * V2l * V2l -> _ @>

                exactly <@ Fun.Lerp : float32 * V3l * V3l -> _ @>
                exactly <@ Fun.Lerp : float * V3l * V3l -> _ @>
                exactly <@ Fun.Lerp : V3f * V3l * V3l -> _ @>
                exactly <@ Fun.Lerp : V3d * V3l * V3l -> _ @>

                exactly <@ Fun.Lerp : float32 * V4l * V4l -> _ @>
                exactly <@ Fun.Lerp : float * V4l * V4l -> _ @>
                exactly <@ Fun.Lerp : V4f * V4l * V4l -> _ @>
                exactly <@ Fun.Lerp : V4d * V4l * V4l -> _ @>

                exactly <@ Fun.Lerp : float32 * C3b * C3b -> _ @>
                exactly <@ Fun.Lerp : float * C3b * C3b -> _ @>
                exactly <@ Fun.Lerp : V3f * C3b * C3b -> _ @>
                exactly <@ Fun.Lerp : V3d * C3b * C3b -> _ @>

                exactly <@ Fun.Lerp : float32 * C4b * C4b -> _ @>
                exactly <@ Fun.Lerp : float * C4b * C4b -> _ @>
                exactly <@ Fun.Lerp : V4f * C4b * C4b -> _ @>
                exactly <@ Fun.Lerp : V4d * C4b * C4b -> _ @>

                exactly <@ Fun.Lerp : float32 * C3us * C3us -> _ @>
                exactly <@ Fun.Lerp : float * C3us * C3us -> _ @>
                exactly <@ Fun.Lerp : V3f * C3us * C3us -> _ @>
                exactly <@ Fun.Lerp : V3d * C3us * C3us -> _ @>

                exactly <@ Fun.Lerp : float32 * C4us * C4us -> _ @>
                exactly <@ Fun.Lerp : float * C4us * C4us -> _ @>
                exactly <@ Fun.Lerp : V4f * C4us * C4us -> _ @>
                exactly <@ Fun.Lerp : V4d * C4us * C4us -> _ @>

                exactly <@ Fun.Lerp : float32 * V2ui * V2ui -> _ @>
                exactly <@ Fun.Lerp : float * V2ui * V2ui -> _ @>
                exactly <@ Fun.Lerp : V2f * V2ui * V2ui -> _ @>
                exactly <@ Fun.Lerp : V2d * V2ui * V2ui -> _ @>

                exactly <@ Fun.Lerp : float32 * V3ui * V3ui -> _ @>
                exactly <@ Fun.Lerp : float32 * C3ui * C3ui -> _ @>
                exactly <@ Fun.Lerp : float * V3ui * V3ui -> _ @>
                exactly <@ Fun.Lerp : float * C3ui * C3ui -> _ @>
                exactly <@ Fun.Lerp : V3f * V3ui * V3ui -> _ @>
                exactly <@ Fun.Lerp : V3f * C3ui * C3ui -> _ @>
                exactly <@ Fun.Lerp : V3d * V3ui * V3ui -> _ @>
                exactly <@ Fun.Lerp : V3d * C3ui * C3ui -> _ @>

                exactly <@ Fun.Lerp : float32 * V4ui * V4ui -> _ @>
                exactly <@ Fun.Lerp : float32 * C4ui * C4ui -> _ @>
                exactly <@ Fun.Lerp : float * V4ui * V4ui -> _ @>
                exactly <@ Fun.Lerp : float * C4ui * C4ui -> _ @>
                exactly <@ Fun.Lerp : V4f * V4ui * V4ui -> _ @>
                exactly <@ Fun.Lerp : V4f * C4ui * C4ui -> _ @>
                exactly <@ Fun.Lerp : V4d * V4ui * V4ui -> _ @>
                exactly <@ Fun.Lerp : V4d * C4ui * C4ui -> _ @>

                exactly <@ Fun.Lerp : float32 * float32 * float32 -> _ @>
                exactly <@ Fun.Lerp : float   * float   * float -> _ @>

                exactly <@ Fun.Lerp : float32 * V2f * V2f -> _ @>
                exactly <@ Fun.Lerp : float32 * V3f * V3f -> _ @>
                exactly <@ Fun.Lerp : float32 * C3f * C3f -> _ @>
                exactly <@ Fun.Lerp : float32 * V4f * V4f -> _ @>
                exactly <@ Fun.Lerp : float32 * C4f * C4f -> _ @>

                exactly <@ Fun.Lerp : float * V2d * V2d -> _ @>
                exactly <@ Fun.Lerp : float * V3d * V3d -> _ @>
                exactly <@ Fun.Lerp : float * C3d * C3d -> _ @>
                exactly <@ Fun.Lerp : float * V4d * V4d -> _ @>
                exactly <@ Fun.Lerp : float * C4d * C4d -> _ @>

                exactly <@ Fun.Lerp : V2f * V2f * V2f -> _ @>
                exactly <@ Fun.Lerp : V3f * V3f * V3f -> _ @>
                exactly <@ Fun.Lerp : V3f * C3f * C3f -> _ @>
                exactly <@ Fun.Lerp : V4f * V4f * V4f -> _ @>
                exactly <@ Fun.Lerp : V4f * C4f * C4f -> _ @>

                exactly <@ Fun.Lerp : V2d * V2d * V2d -> _ @>
                exactly <@ Fun.Lerp : V3d * V3d * V3d -> _ @>
                exactly <@ Fun.Lerp : V3d * C3d * C3d -> _ @>
                exactly <@ Fun.Lerp : V4d * V4d * V4d -> _ @>
                exactly <@ Fun.Lerp : V4d * C4d * C4d -> _ @>
            ]

            op "mix", [
                exactly <@ lerp : int8  -> int8  -> float32 -> _ @>
                exactly <@ lerp : int8  -> int8  -> float   -> _ @>

                exactly <@ lerp : int16 -> int16 -> float32 -> _ @>
                exactly <@ lerp : int16 -> int16 -> float   -> _ @>

                exactly <@ lerp : int32 -> int32 -> float32 -> _ @>
                exactly <@ lerp : int32 -> int32 -> float   -> _ @>

                exactly <@ lerp : int64 -> int64 -> float32 -> _ @>
                exactly <@ lerp : int64 -> int64 -> float   -> _ @>

                exactly <@ lerp : uint8  -> uint8  -> float32 -> _ @>
                exactly <@ lerp : uint8  -> uint8  -> float   -> _ @>

                exactly <@ lerp : uint16 -> uint16 -> float32 -> _ @>
                exactly <@ lerp : uint16 -> uint16 -> float   -> _ @>

                exactly <@ lerp : uint32 -> uint32 -> float32 -> _ @>
                exactly <@ lerp : uint32 -> uint32 -> float   -> _ @>

                exactly <@ lerp : uint64 -> uint64 -> float32 -> _ @>
                exactly <@ lerp : uint64 -> uint64 -> float   -> _ @>

                exactly <@ lerp : V2i -> V2i -> float32 -> _ @>
                exactly <@ lerp : V2i -> V2i -> float -> _ @>
                exactly <@ lerp : V2i -> V2i -> V2f -> _ @>
                exactly <@ lerp : V2i -> V2i -> V2d -> _ @>

                exactly <@ lerp : V3i -> V3i -> float32 -> _ @>
                exactly <@ lerp : V3i -> V3i -> float -> _ @>
                exactly <@ lerp : V3i -> V3i -> V3f -> _ @>
                exactly <@ lerp : V3i -> V3i -> V3d -> _ @>

                exactly <@ lerp : V4i -> V4i -> float32 -> _ @>
                exactly <@ lerp : V4i -> V4i -> float -> _ @>
                exactly <@ lerp : V4i -> V4i -> V4f -> _ @>
                exactly <@ lerp : V4i -> V4i -> V4d -> _ @>

                exactly <@ lerp : V2l -> V2l -> float32 -> _ @>
                exactly <@ lerp : V2l -> V2l -> float -> _ @>
                exactly <@ lerp : V2l -> V2l -> V2f -> _ @>
                exactly <@ lerp : V2l -> V2l -> V2d -> _ @>

                exactly <@ lerp : V3l -> V3l -> float32 -> _ @>
                exactly <@ lerp : V3l -> V3l -> float -> _ @>
                exactly <@ lerp : V3l -> V3l -> V3f -> _ @>
                exactly <@ lerp : V3l -> V3l -> V3d -> _ @>

                exactly <@ lerp : V4l -> V4l -> float32 -> _ @>
                exactly <@ lerp : V4l -> V4l -> float -> _ @>
                exactly <@ lerp : V4l -> V4l -> V4f -> _ @>
                exactly <@ lerp : V4l -> V4l -> V4d -> _ @>

                exactly <@ lerp : C3b -> C3b -> float32 -> _ @>
                exactly <@ lerp : C3b -> C3b -> float -> _ @>
                exactly <@ lerp : C3b -> C3b -> V3f -> _ @>
                exactly <@ lerp : C3b -> C3b -> V3d -> _ @>

                exactly <@ lerp : C4b -> C4b -> float32 -> _ @>
                exactly <@ lerp : C4b -> C4b -> float -> _ @>
                exactly <@ lerp : C4b -> C4b -> V4f -> _ @>
                exactly <@ lerp : C4b -> C4b -> V4d -> _ @>

                exactly <@ lerp : C3us -> C3us -> float32 -> _ @>
                exactly <@ lerp : C3us -> C3us -> float -> _ @>
                exactly <@ lerp : C3us -> C3us -> V3f -> _ @>
                exactly <@ lerp : C3us -> C3us -> V3d -> _ @>

                exactly <@ lerp : C4us -> C4us -> float32 -> _ @>
                exactly <@ lerp : C4us -> C4us -> float -> _ @>
                exactly <@ lerp : C4us -> C4us -> V4f -> _ @>
                exactly <@ lerp : C4us -> C4us -> V4d -> _ @>

                exactly <@ lerp : V2ui -> V2ui -> float32 -> _ @>
                exactly <@ lerp : V2ui -> V2ui -> float -> _ @>
                exactly <@ lerp : V2ui -> V2ui -> V2f -> _ @>
                exactly <@ lerp : V2ui -> V2ui -> V2d -> _ @>

                exactly <@ lerp : V3ui -> V3ui -> float32 -> _ @>
                exactly <@ lerp : C3ui -> C3ui -> float32 -> _ @>
                exactly <@ lerp : V3ui -> V3ui -> float -> _ @>
                exactly <@ lerp : C3ui -> C3ui -> float -> _ @>
                exactly <@ lerp : V3ui -> V3ui -> V3f -> _ @>
                exactly <@ lerp : C3ui -> C3ui -> V3f -> _ @>
                exactly <@ lerp : V3ui -> V3ui -> V3d -> _ @>
                exactly <@ lerp : C3ui -> C3ui -> V3d -> _ @>

                exactly <@ lerp : V4ui -> V4ui -> float32 -> _ @>
                exactly <@ lerp : C4ui -> C4ui -> float32 -> _ @>
                exactly <@ lerp : V4ui -> V4ui -> float -> _ @>
                exactly <@ lerp : C4ui -> C4ui -> float -> _ @>
                exactly <@ lerp : V4ui -> V4ui -> V4f -> _ @>
                exactly <@ lerp : C4ui -> C4ui -> V4f -> _ @>
                exactly <@ lerp : V4ui -> V4ui -> V4d -> _ @>
                exactly <@ lerp : C4ui -> C4ui -> V4d -> _ @>

                generic <@ lerp : V3d -> V3d -> float -> V3d @>
            ]

            op "fma", [
                exactly <@ Fun.MultiplyAdd : float   * float   * float -> _ @>
                exactly <@ Fun.MultiplyAdd : float32 * float32 * float32 -> _ @>
                exactly <@ Fun.MultiplyAdd : V2f     * V2f     * V2f -> _ @>
                exactly <@ Fun.MultiplyAdd : V3f     * V3f     * V3f -> _ @>
                exactly <@ Fun.MultiplyAdd : V4f     * V4f     * V4f -> _ @>
                exactly <@ Fun.MultiplyAdd : V2d     * V2d     * V2d -> _ @>
                exactly <@ Fun.MultiplyAdd : V3d     * V3d     * V3d -> _ @>
                exactly <@ Fun.MultiplyAdd : V4d     * V4d     * V4d -> _ @>

                generic <@ madd : float -> float -> float -> float @>

                exactly <@ Fun.MultiplyAdd : V2f *  float32 *  V2f -> _ @>
                exactly <@ madd            : V2f -> float32 -> V2f -> _ @>

                exactly <@ Fun.MultiplyAdd : float32 * V2f * V2f -> _ @>

                exactly <@ Fun.MultiplyAdd : V2d *  float *  V2d -> _ @>
                exactly <@ madd            : V2d -> float -> V2d -> _ @>

                exactly <@ Fun.MultiplyAdd : float * V2d * V2d -> _ @>

                exactly <@ Fun.MultiplyAdd : V3f *  float32 *  V3f -> _ @>
                exactly <@ madd            : V3f -> float32 -> V3f -> _ @>

                exactly <@ Fun.MultiplyAdd : float32 * V3f * V3f -> _ @>

                exactly <@ Fun.MultiplyAdd : V3d *  float *  V3d -> _ @>
                exactly <@ madd            : V3d -> float -> V3d -> _ @>

                exactly <@ Fun.MultiplyAdd : float * V3d * V3d -> _ @>

                exactly <@ Fun.MultiplyAdd : V4f *  float32 *  V4f -> _ @>
                exactly <@ madd            : V4f -> float32 -> V4f -> _ @>

                exactly <@ Fun.MultiplyAdd : float32 * V4f * V4f -> _ @>

                exactly <@ Fun.MultiplyAdd : V4d *  float *  V4d -> _ @>
                exactly <@ madd            : V4d -> float -> V4d -> _ @>

                exactly <@ Fun.MultiplyAdd : float * V4d * V4d -> _ @>
            ]

            op "isnan", [
                exactly <@ Fun.IsNaN : float32 -> bool @>
                exactly <@ Fun.IsNaN : float -> bool @>
                exactly <@ isNaN : float32 -> bool @>
                exactly <@ isNaN : float -> bool @>
                exactly <@ Single.IsNaN @>
                exactly <@ Double.IsNaN @>
            ]

            op "isnan_any", [
                exactly <@ Fun.IsNaN : V2f -> bool @>
                exactly <@ Fun.IsNaN : V3f -> bool @>
                exactly <@ Fun.IsNaN : V4f -> bool @>
                exactly <@ Fun.IsNaN : V2d -> bool @>
                exactly <@ Fun.IsNaN : V3d -> bool @>
                exactly <@ Fun.IsNaN : V4d -> bool @>
                exactly <@ Vec.AnyNaN : V2f -> bool @>
                exactly <@ Vec.AnyNaN : V3f -> bool @>
                exactly <@ Vec.AnyNaN : V4f -> bool @>
                exactly <@ Vec.AnyNaN : V2d -> bool @>
                exactly <@ Vec.AnyNaN : V3d -> bool @>
                exactly <@ Vec.AnyNaN : V4d -> bool @>
                exactly <@ fun (v : V2f) -> v.IsNaN @>
                exactly <@ fun (v : V3f) -> v.IsNaN @>
                exactly <@ fun (v : V4f) -> v.IsNaN @>
                exactly <@ fun (v : V2d) -> v.IsNaN @>
                exactly <@ fun (v : V3d) -> v.IsNaN @>
                exactly <@ fun (v : V4d) -> v.IsNaN @>
                exactly <@ fun (v : V2f) -> v.AnyNaN @>
                exactly <@ fun (v : V3f) -> v.AnyNaN @>
                exactly <@ fun (v : V4f) -> v.AnyNaN @>
                exactly <@ fun (v : V2d) -> v.AnyNaN @>
                exactly <@ fun (v : V3d) -> v.AnyNaN @>
                exactly <@ fun (v : V4d) -> v.AnyNaN @>
                generic <@ isNaN : float -> _ @>
            ]

            op "isnan_all", [
                exactly <@ Vec.AllNaN : V2f -> bool @>
                exactly <@ Vec.AllNaN : V3f -> bool @>
                exactly <@ Vec.AllNaN : V4f -> bool @>
                exactly <@ Vec.AllNaN : V2d -> bool @>
                exactly <@ Vec.AllNaN : V3d -> bool @>
                exactly <@ Vec.AllNaN : V4d -> bool @>
                exactly <@ fun (v : V2f) -> v.AllNaN @>
                exactly <@ fun (v : V3f) -> v.AllNaN @>
                exactly <@ fun (v : V4f) -> v.AllNaN @>
                exactly <@ fun (v : V2d) -> v.AllNaN @>
                exactly <@ fun (v : V3d) -> v.AllNaN @>
                exactly <@ fun (v : V4d) -> v.AllNaN @>
            ]

            op "isinf", [
                exactly <@ Fun.IsInfinity : float32 -> bool @>
                exactly <@ Fun.IsInfinity : float -> bool @>
                exactly <@ isInfinity : float32 -> bool @>
                exactly <@ isInfinity : float -> bool @>
                exactly <@ Single.IsInfinity @>
                exactly <@ Double.IsInfinity @>
            ]

            op "isinf_any", [
                exactly <@ Fun.IsInfinity : V2f -> bool @>
                exactly <@ Fun.IsInfinity : V3f -> bool @>
                exactly <@ Fun.IsInfinity : V4f -> bool @>
                exactly <@ Fun.IsInfinity : V2d -> bool @>
                exactly <@ Fun.IsInfinity : V3d -> bool @>
                exactly <@ Fun.IsInfinity : V4d -> bool @>
                exactly <@ Vec.AnyInfinity : V2f -> bool @>
                exactly <@ Vec.AnyInfinity : V3f -> bool @>
                exactly <@ Vec.AnyInfinity : V4f -> bool @>
                exactly <@ Vec.AnyInfinity : V2d -> bool @>
                exactly <@ Vec.AnyInfinity : V3d -> bool @>
                exactly <@ Vec.AnyInfinity : V4d -> bool @>
                exactly <@ fun (v : V2f) -> v.IsInfinity @>
                exactly <@ fun (v : V3f) -> v.IsInfinity @>
                exactly <@ fun (v : V4f) -> v.IsInfinity @>
                exactly <@ fun (v : V2d) -> v.IsInfinity @>
                exactly <@ fun (v : V3d) -> v.IsInfinity @>
                exactly <@ fun (v : V4d) -> v.IsInfinity @>
                exactly <@ fun (v : V2f) -> v.AnyInfinity @>
                exactly <@ fun (v : V3f) -> v.AnyInfinity @>
                exactly <@ fun (v : V4f) -> v.AnyInfinity @>
                exactly <@ fun (v : V2d) -> v.AnyInfinity @>
                exactly <@ fun (v : V3d) -> v.AnyInfinity @>
                exactly <@ fun (v : V4d) -> v.AnyInfinity @>
                generic <@ isInfinity : float -> _ @>
            ]

            op "isinf_all", [
                exactly <@ Vec.AllInfinity : V2f -> bool @>
                exactly <@ Vec.AllInfinity : V3f -> bool @>
                exactly <@ Vec.AllInfinity : V4f -> bool @>
                exactly <@ Vec.AllInfinity : V2d -> bool @>
                exactly <@ Vec.AllInfinity : V3d -> bool @>
                exactly <@ Vec.AllInfinity : V4d -> bool @>
                exactly <@ fun (v : V2f) -> v.AllInfinity @>
                exactly <@ fun (v : V3f) -> v.AllInfinity @>
                exactly <@ fun (v : V4f) -> v.AllInfinity @>
                exactly <@ fun (v : V2d) -> v.AllInfinity @>
                exactly <@ fun (v : V3d) -> v.AllInfinity @>
                exactly <@ fun (v : V4d) -> v.AllInfinity @>
            ]

            op "distance", [
                exactly <@ Vec.Distance : V2i * V2i  -> _ @>
                exactly <@ Vec.Distance : V3i * V3i  -> _ @>
                exactly <@ Vec.Distance : V4i * V4i  -> _ @>
                exactly <@ Vec.Distance : V2l * V2l  -> _ @>
                exactly <@ Vec.Distance : V3l * V3l  -> _ @>
                exactly <@ Vec.Distance : V4l * V4l  -> _ @>
                exactly <@ Vec.Distance : V2f * V2f  -> _ @>
                exactly <@ Vec.Distance : V3f * V3f  -> _ @>
                exactly <@ Vec.Distance : V4f * V4f  -> _ @>
                exactly <@ Vec.Distance : V2d * V2d  -> _ @>
                exactly <@ Vec.Distance : V3d * V3d  -> _ @>
                exactly <@ Vec.Distance : V4d * V4d  -> _ @>
                generic <@ Vec.distance : V4d -> V4d -> _ @>
            ]

            op "normalize", [
                exactly <@ Vec.Normalized : V2f -> _ @>
                exactly <@ Vec.Normalized : V3f -> _ @>
                exactly <@ Vec.Normalized : V4f -> _ @>
                exactly <@ Vec.Normalized : V2d -> _ @>
                exactly <@ Vec.Normalized : V3d -> _ @>
                exactly <@ Vec.Normalized : V4d -> _ @>
                exactly <@ fun (v : V2f) -> v.Normalized @>
                exactly <@ fun (v : V3f) -> v.Normalized @>
                exactly <@ fun (v : V4f) -> v.Normalized @>
                exactly <@ fun (v : V2d) -> v.Normalized @>
                exactly <@ fun (v : V3d) -> v.Normalized @>
                exactly <@ fun (v : V4d) -> v.Normalized @>
                generic <@ Vec.normalize : V3d -> V3d @>

                exactly <@ Vec.Normalized : V2i  -> _ @>
                exactly <@ Vec.Normalized : V2ui -> _ @>
                exactly <@ Vec.Normalized : V2l  -> _ @>
                exactly <@ Vec.normalize  : V2i  -> _ @>
                exactly <@ Vec.normalize  : V2ui -> _ @>
                exactly <@ Vec.normalize  : V2l  -> _ @>
                exactly <@ fun (v : V2i)  -> v.Normalized @>
                exactly <@ fun (v : V2ui) -> v.Normalized @>
                exactly <@ fun (v : V2l)  -> v.Normalized @>

                exactly <@ Vec.Normalized : V3i  -> _ @>
                exactly <@ Vec.Normalized : V3ui -> _ @>
                exactly <@ Vec.Normalized : V3l  -> _ @>
                exactly <@ Vec.normalize  : V3i  -> _ @>
                exactly <@ Vec.normalize  : V3ui -> _ @>
                exactly <@ Vec.normalize  : V3l  -> _ @>
                exactly <@ fun (v : V3i)  -> v.Normalized @>
                exactly <@ fun (v : V3ui) -> v.Normalized @>
                exactly <@ fun (v : V3l)  -> v.Normalized @>

                exactly <@ Vec.Normalized : V4i  -> _ @>
                exactly <@ Vec.Normalized : V4ui -> _ @>
                exactly <@ Vec.Normalized : V4l  -> _ @>
                exactly <@ Vec.normalize  : V4i  -> _ @>
                exactly <@ Vec.normalize  : V4ui -> _ @>
                exactly <@ Vec.normalize  : V4l  -> _ @>
                exactly <@ fun (v : V4i)  -> v.Normalized @>
                exactly <@ fun (v : V4ui) -> v.Normalized @>
                exactly <@ fun (v : V4l)  -> v.Normalized @>
            ]

            op "reflect", [
                exactly <@ Vec.Reflect : V2f * V2f -> _ @>
                exactly <@ Vec.Reflect : V3f * V3f -> _ @>
                exactly <@ Vec.Reflect : V4f * V4f -> _ @>
                exactly <@ Vec.Reflect : V2d * V2d -> _ @>
                exactly <@ Vec.Reflect : V3d * V3d -> _ @>
                exactly <@ Vec.Reflect : V4d * V4d -> _ @>
            ]

            opArgs "reflect" [1; 0], [
                generic <@ Vec.reflect : V3d -> V3d -> V3d @>
            ]

            op "refract", [
                exactly <@ Vec.Refract : V2f * V2f * _ -> _ @>
                exactly <@ Vec.Refract : V3f * V3f * _ -> _ @>
                exactly <@ Vec.Refract : V4f * V4f * _ -> _ @>
                exactly <@ Vec.Refract : V2d * V2d * _ -> _ @>
                exactly <@ Vec.Refract : V3d * V3d * _ -> _ @>
                exactly <@ Vec.Refract : V4d * V4d * _ -> _ @>
            ]

            opArgs "refract" [2; 1; 0], [
                generic <@ Vec.refract : float -> V3d -> V3d -> V3d @>
            ]

            op "determinant", [
                exactly <@ Mat.Determinant : M22f -> _ @>
                exactly <@ Mat.Determinant : M33f -> _ @>
                exactly <@ Mat.Determinant : M44f -> _ @>
                exactly <@ Mat.Determinant : M22d -> _ @>
                exactly <@ Mat.Determinant : M33d -> _ @>
                exactly <@ Mat.Determinant : M44d -> _ @>
                exactly <@ fun (v : M22f) -> v.Determinant @>
                exactly <@ fun (v : M33f) -> v.Determinant @>
                exactly <@ fun (v : M44f) -> v.Determinant @>
                exactly <@ fun (v : M22d) -> v.Determinant @>
                exactly <@ fun (v : M33d) -> v.Determinant @>
                exactly <@ fun (v : M44d) -> v.Determinant @>
                generic <@ Mat.det : M22d -> float @>
            ]

            op "inverse", [
                exactly <@ Mat.Inverse : M22f -> _ @>
                exactly <@ Mat.Inverse : M33f -> _ @>
                exactly <@ Mat.Inverse : M44f -> _ @>
                exactly <@ Mat.Inverse : M22d -> _ @>
                exactly <@ Mat.Inverse : M33d -> _ @>
                exactly <@ Mat.Inverse : M44d -> _ @>
                exactly <@ fun (v : M22f) -> v.Inverse @>
                exactly <@ fun (v : M33f) -> v.Inverse @>
                exactly <@ fun (v : M44f) -> v.Inverse @>
                exactly <@ fun (v : M22d) -> v.Inverse @>
                exactly <@ fun (v : M33d) -> v.Inverse @>
                exactly <@ fun (v : M44d) -> v.Inverse @>
                generic <@ Mat.inverse : M22d -> M22d @>
            ]

            op "atomicAdd", [
                exactly <@ Atomic.Add : int ref * _ -> _ @>
                exactly <@ Atomic.Add : uint ref * _ -> _ @>
            ]

            op "atomicMin", [
                exactly <@ Atomic.Min : int ref * _ -> _ @>
                exactly <@ Atomic.Min : uint ref * _ -> _ @>
            ]

            op "atomicMax", [
                exactly <@ Atomic.Max : int ref * _ -> _ @>
                exactly <@ Atomic.Max : uint ref * _ -> _ @>
            ]

            op "atomicAnd", [
                exactly <@ Atomic.And : int ref * _ -> _ @>
                exactly <@ Atomic.And : uint ref * _ -> _ @>
            ]

            op "atomicOr", [
                exactly <@ Atomic.Or : int ref * _ -> _ @>
                exactly <@ Atomic.Or : uint ref * _ -> _ @>
            ]

            op "atomicXor", [
                exactly <@ Atomic.Xor : int ref * _ -> _ @>
                exactly <@ Atomic.Xor : uint ref * _ -> _ @>
            ]

            op "atomicExchange", [
                exactly <@ Atomic.Exchange : int ref * _ -> _ @>
                exactly <@ Atomic.Exchange : uint ref * _ -> _ @>
            ]

            op "atomicCompSwap", [
                exactly <@ Atomic.CompareExchange : int ref * _ * _ -> _ @>
                exactly <@ Atomic.CompareExchange : uint ref * _ * _ -> _ @>
            ]

            op "extractBits", [
                exactly <@ Bitwise.BitFieldExtract : uint32 * _ * _ -> _ @>
                exactly <@ Bitwise.BitFieldExtract : int * _ * _ -> _ @>
                exactly <@ Bitwise.BitFieldExtract : uint64 * _ * _ -> _ @>
                exactly <@ Bitwise.BitFieldExtract : int64 * _ * _ -> _ @>
            ]

            op "insertBits", [
                exactly <@ Bitwise.BitFieldInsert : uint32 * _ * _ * _ -> _ @>
                exactly <@ Bitwise.BitFieldInsert : int * _ * _ * _ -> _ @>
                exactly <@ Bitwise.BitFieldInsert : uint64 * _ * _ * _ -> _ @>
                exactly <@ Bitwise.BitFieldInsert : int64 * _ * _ * _ -> _ @>
            ]

            op "reverseBits", [
                exactly <@ Bitwise.BitFieldReverse : uint32 -> _ @>
                exactly <@ Bitwise.BitFieldReverse : int -> _ @>
                exactly <@ Bitwise.BitFieldReverse : uint64 -> _ @>
                exactly <@ Bitwise.BitFieldReverse : int64 -> _ @>
            ]

            op "countOneBits", [
                exactly <@ Bitwise.BitCount : uint32 -> _ @>
                exactly <@ Bitwise.BitCount : int -> _ @>
                exactly <@ Bitwise.BitCount : uint64 -> _ @>
                exactly <@ Bitwise.BitCount : int64 -> _ @>
            ]

            op "firstLeadingBit", [
                exactly <@ Bitwise.MSB : uint32 -> _ @>
                exactly <@ Bitwise.MSB : int -> _ @>
                exactly <@ Bitwise.MSB : uint64 -> _ @>
                exactly <@ Bitwise.MSB : int64 -> _ @>
            ]

            op "firstTrailingBit", [
                exactly <@ Bitwise.LSB : uint32 -> _ @>
                exactly <@ Bitwise.LSB : int -> _ @>
                exactly <@ Bitwise.LSB : uint64 -> _ @>
                exactly <@ Bitwise.LSB : int64 -> _ @>
            ]

            op "floatBitsToInt", [
                exactly <@ Fun.FloatToBits : float32 -> _ @>
                exactly <@ Bitwise.FloatBitsToInt @>
            ]

            op "floatBitsToUint", [
                exactly <@ Bitwise.FloatBitsToUInt @>
            ]

            op "intBitsToFloat", [
                exactly <@ Fun.FloatFromBits : int32 -> _ @>
                exactly <@ Bitwise.IntBitsToFloat @>
            ]

            op "uintBitsToFloat", [
                exactly <@ Bitwise.UIntBitsToFloat @>
            ]

            op "pack2x16unorm", [
                exactly <@ packUnorm2x16 @>
            ]

            op "pack2x16snorm", [
                exactly <@ packSnorm2x16 @>
            ]

            op "pack4x8unorm", [
                exactly <@ packUnorm4x8 @>
            ]

            op "pack4x8snorm", [
                exactly <@ packSnorm4x8 @>
            ]

            op "unpack2x16unorm", [
                exactly <@ unpackUnorm2x16 @>
            ]

            op "unpack2x16snorm", [
                exactly <@ unpackSnorm2x16 @>
            ]

            op "unpack4x8unorm", [
                exactly <@ unpackUnorm4x8 @>
            ]

            op "unpack4x8snorm", [
                exactly <@ unpackSnorm4x8 @>
            ]

            op "dpdx", [
                generic <@ ddx : float -> _ @>
            ]

            op "dpdy", [
                generic <@ ddy : float -> _ @>
            ]

            op "dpdxFine", [
                generic <@ ddxFine : float -> _ @>
            ]

            op "dpdyFine", [
                generic <@ ddyFine : float -> _ @>
            ]

            op "dpdxCoarse", [
                generic <@ ddxCoarse : float -> _ @>
            ]

            op "dpdyCoarse", [
                generic <@ ddyCoarse : float -> _ @>
            ]

            op "discard", [
                exactly <@ discard @>
            ]

            op "unsupported:geometry", [
                exactly <@ emitVertex @>

                exactly <@ restartStrip @>
                exactly <@ endPrimitive @>
            ]

            op "numWorkgroups", [
                exactly <@ getWorkGroupCount @>
            ]

            op "workgroupId", [
                exactly <@ getWorkGroupId @>
            ]

            op "localInvocationId", [
                exactly <@ getLocalId @>
            ]

            op "globalInvocationId", [
                exactly <@ getGlobalId @>
            ]

            op "localInvocationIndex", [
                exactly <@ getLocalIndex @>
            ]

            op "workgroupSize", [
                exactly <@ getWorkGroupSize @>
            ]

            op "workgroupBarrier", [
                exactly <@ barrier @>
            ]

            op "unsupported:raytracing", [
                MethodInfo.traceRay

                MethodInfo.executeCallable

                MethodInfo.reportIntersection

                exactly <@ ignoreIntersection @>

                exactly <@ terminateRay @>
            ]
        ]

    let private sampleType (valueType : Type) =
        match valueType.Name with
        | "V4i" | "Int32" -> WGSLScalar.I32
        | "V4ui" | "UInt32" -> WGSLScalar.U32
        | _ -> WGSLScalar.F32

    /// The intrinsic type of FShade's samplers.
    let tryGetType (t : Type) : option<CIntrinsicType> =
        match t with
        | SamplerType(dim, isArray, isShadow, isMS, valueType) ->
            let texture =
                {
                    dimension  = dim
                    isArray    = isArray
                    isShadow   = isShadow
                    isMS       = isMS
                    sampleType = sampleType valueType
                }
            Some { intrinsicTypeName = t.Name; tag = { WGSLSamplerType.texture = texture } }

        | ImageType _ ->
            unsupported "storage images (%s) are not supported by the WGSL backend" t.Name

        | _ ->
            None

    /// Methods of FShade's sampler types.
    let tryGetTextureCall (mi : MethodInfo) : option<CIntrinsic> =
        match mi with
        | Method(name, (SamplerType(dim, isArray, isShadow, isMS, valueType) as sam :: _)) when mi.DeclaringType = sam ->
            let texture =
                {
                    dimension  = dim
                    isArray    = isArray
                    isShadow   = isShadow
                    isMS       = isMS
                    sampleType = sampleType valueType
                }
            Some (CIntrinsic.tagged { WGSLTextureCall.name = name; texture = texture })

        | Method(_, (ImageType _ as img :: _)) when mi.DeclaringType = img ->
            unsupported "storage images (%s) are not supported by the WGSL backend" img.Name

        | _ ->
            None
