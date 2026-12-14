namespace FShade.GLSL.Utilities


open System
open System.Reflection
open System.Collections.Generic

open Microsoft.FSharp.Quotations
open Microsoft.FSharp.Quotations.Patterns
open Microsoft.FSharp.Quotations.ExprShape


open FShade
open FShade.Imperative

[<AutoOpen>]
module internal Operators =
    let exactly (e : Expr) = MethodTable.exactly e
    let generic (e : Expr) = MethodTable.generic e

module internal String =
    let private lineBreak = System.Text.RegularExpressions.Regex("\r\n")

    let indent (str : string) =
        let lines = lineBreak.Split str
        let prefix = "    "
        lines |> Seq.map (fun l -> if l.Length > 0 then prefix + l else l) |> String.concat "\r\n"
