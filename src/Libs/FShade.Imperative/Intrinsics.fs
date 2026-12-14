namespace FShade

open System
open FShade.Imperative

[<AbstractClass>]
[<AttributeUsage(AttributeTargets.Property ||| AttributeTargets.Method, AllowMultiple = true)>]
type IntrinsicAttribute() =
    inherit Attribute()
    abstract member Intrinsic : CIntrinsic


type GLSLIntrinsicAttribute private(format : string, requiredExtensions : Set<string>) =
    inherit IntrinsicAttribute()

    override x.Intrinsic =
        {
            intrinsicName = null
            tag = format
            arguments = None
            additional = requiredExtensions
            isSamplerFunction = false
        }

    new(format : string) = GLSLIntrinsicAttribute(format, Set.empty)
    new(format : string, [<ParamArray>] requiredExtensions : string[]) = GLSLIntrinsicAttribute(format, Set.ofArray requiredExtensions)

/// Marks a method as a WGSL intrinsic. The format is emitted verbatim by the
/// WGSL backend, with `{0}`, `{1}`, ... replaced by the arguments.
type WGSLIntrinsicAttribute(format : string) =
    inherit IntrinsicAttribute()

    override x.Intrinsic =
        {
            intrinsicName = null
            tag = format
            arguments = None
            additional = null
            isSamplerFunction = false
        }

/// Lookup tables from methods to backend-specific values. Backends use them
/// to map the methods of the shader DSL to their intrinsics.
module MethodTable =
    open System.Reflection
    open System.Collections.Generic
    open Microsoft.FSharp.Quotations
    open Microsoft.FSharp.Quotations.Patterns
    open Microsoft.FSharp.Quotations.ExprShape

    let rec tryGetMethod (e : Expr) =
        match e with
        | Call(_,mi,_) -> Some mi
        | PropertyGet(_,pi,_) -> Some pi.GetMethod

        | ShapeVar _ -> None
        | ShapeLambda(_,b) -> tryGetMethod b
        | ShapeCombination(_,args) -> args |> List.tryPick tryGetMethod

    let getMethod (e : Expr) =
        e |> tryGetMethod |> Option.get

    /// The method called by the given quotation.
    let exactly (e : Expr) =
        getMethod e

    /// The generic definition of the method called by the given quotation.
    let generic (e : Expr) =
        let mi = getMethod e
        if mi.IsGenericMethod then mi.GetGenericMethodDefinition()
        else mi

    /// Creates a lookup function. Generic methods also match their definition.
    let ofList (list : list<'a * list<MethodInfo>>) =
        let store = Dictionary<MethodInfo, 'a>()

        for (value, mis) in list do
            for mi in mis do
                store.[mi] <- value

        fun (mi : MethodInfo) ->
            match store.TryGetValue mi with
            | (true, v) ->
                ValueSome v

            | _ ->
                if mi.IsGenericMethod then
                    match store.TryGetValue (mi.GetGenericMethodDefinition()) with
                    | (true, v) -> ValueSome v
                    | _ -> ValueNone
                else
                    ValueNone

[<AutoOpen>]
module ``Reflection Helpers`` =

    type System.Reflection.MethodBase with
        member x.Intrinsic<'a when 'a :> IntrinsicAttribute>() =
            let att = x.GetCustomAttributes(typeof<'a>, true) |> Seq.map unbox<IntrinsicAttribute> |> Seq.toList
            match att with
                | h :: _ -> Some h.Intrinsic
                | _ -> None
