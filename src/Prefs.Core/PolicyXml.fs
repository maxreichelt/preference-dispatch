/// Load a preference document: XSD validation, parsing, then the semantic
/// checks a schema cannot express.
module Prefs.Core.PolicyXml

open System
open System.Globalization
open System.IO
open System.Xml
open System.Xml.Linq
open System.Xml.Schema
open Prefs.Core.Model

let ns = XNamespace.Get "urn:prefs:policy"

type LoadResult =
    { Preferences: Preferences option
      /// SHA-256 of the canonical form, issued only for a valid document. It
      /// identifies content, not a version: two documents that mean the same
      /// thing (whitespace, comments, attribute order aside) hash the same.
      Hash: string option
      Errors: string list
      Warnings: string list }

/// Canonical form: comments and insignificant whitespace removed, attributes
/// sorted, no formatting. Hashing this lets a hosted validator answer with a
/// hash that a hub or appliance can check against the document it was given.
let canonicalHash (xml: string) =
    let doc = XDocument.Parse(xml, LoadOptions.None)
    doc.DescendantNodes() |> Seq.filter (fun n -> n :? XComment) |> List.ofSeq |> List.iter (fun n -> n.Remove())
    for e in doc.Descendants() |> List.ofSeq do
        let attrs = e.Attributes() |> Seq.sortBy (fun a -> a.Name.NamespaceName, a.Name.LocalName) |> List.ofSeq
        e.RemoveAttributes()
        for a in attrs do
            e.Add(XAttribute(a.Name, a.Value.Trim()))
    let canonical = doc.Root.ToString(SaveOptions.DisableFormatting)
    use sha = System.Security.Cryptography.SHA256.Create()
    sha.ComputeHash(System.Text.Encoding.UTF8.GetBytes canonical)
    |> Array.map (fun b -> b.ToString("x2"))
    |> String.concat ""

let private schemaSet (xsdPath: string) =
    let set = XmlSchemaSet()
    set.Add("urn:prefs:policy", xsdPath) |> ignore
    set.Compile()
    set

/// Validate against the XSD. Returns the schema errors (empty when valid).
let validate (xsdPath: string) (xml: string) =
    let errors = ResizeArray<string>()
    let settings = XmlReaderSettings(ValidationType = ValidationType.Schema)
    settings.Schemas <- schemaSet xsdPath
    settings.ValidationFlags <- settings.ValidationFlags ||| XmlSchemaValidationFlags.ReportValidationWarnings
    settings.ValidationEventHandler.Add(fun e ->
        errors.Add(sprintf "line %d: %s" e.Exception.LineNumber e.Message))
    use reader = XmlReader.Create(new StringReader(xml), settings)
    try
        while reader.Read() do ()
    with :? XmlException as e -> errors.Add e.Message
    List.ofSeq errors

let private attr (e: XElement) (name: string) =
    match e.Attribute(XName.Get name) with
    | null -> None
    | a -> Some a.Value

let private num (s: string) = Double.Parse(s, CultureInfo.InvariantCulture)

let private clock (s: string) =
    let parts = s.Split ':'
    int parts.[0] * 60 + int parts.[1]

let private day =
    function
    | "Mon" -> DayOfWeek.Monday
    | "Tue" -> DayOfWeek.Tuesday
    | "Wed" -> DayOfWeek.Wednesday
    | "Thu" -> DayOfWeek.Thursday
    | "Fri" -> DayOfWeek.Friday
    | "Sat" -> DayOfWeek.Saturday
    | _ -> DayOfWeek.Sunday

let private words (s: string) =
    s.Split([| ' '; '\t'; '\n' |], StringSplitOptions.RemoveEmptyEntries) |> List.ofArray

let rec private cond (e: XElement) : Cond =
    let children () = e.Elements() |> Seq.map cond |> List.ofSeq
    match e.Name.LocalName with
    | "all" -> All(children ())
    | "any" -> Any(children ())
    | "not" -> Not(cond (Seq.head (e.Elements())))
    | "during" -> During((attr e "period").Value, attr e "before" |> Option.map int)
    | "is" -> Is (attr e "signal").Value
    | "compare" ->
        let op =
            match (attr e "op").Value with
            | "lt" -> Lt
            | "le" -> Le
            | "gt" -> Gt
            | "ge" -> Ge
            | _ -> Eq
        Compare((attr e "signal").Value, op, num (attr e "value").Value)
    | other -> failwithf "unknown condition element %s" other

/// The single condition inside a wrapper element such as <when> or <discharge>.
let private inner (e: XElement) = cond (Seq.head (e.Elements()))

let private child (e: XElement) (name: string) =
    match e.Element(ns + name) with
    | null -> None
    | c -> Some c

let private parse (doc: XDocument) : Preferences =
    let root = doc.Root

    let periods =
        match child root "periods" with
        | None -> Map.empty
        | Some ps ->
            ps.Elements(ns + "period")
            |> Seq.map (fun p ->
                let name = (attr p "name").Value
                let body = Seq.head (p.Elements())
                let def =
                    match body.Name.LocalName with
                    | "external" -> External (attr body "feed").Value
                    | _ ->
                        Recurring
                            { Days = attr body "days" |> Option.map (words >> List.map day >> Set.ofList)
                              Months = attr body "months" |> Option.map (words >> List.map int >> Set.ofList)
                              Window =
                                match attr body "start", attr body "end" with
                                | Some s, Some e -> Some(clock s, clock e)
                                | _ -> None }
                name, def)
            |> Map.ofSeq

    let signals =
        match child root "signals" with
        | None -> Map.empty
        | Some ss ->
            ss.Elements(ns + "signal")
            |> Seq.map (fun s -> (attr s "name").Value, cond (Seq.head (s.Elements())))
            |> Map.ofSeq

    let supply =
        child root "supply"
        |> Option.map (fun s ->
            { ReserveSoc = child s "reserve" |> Option.map (fun r -> num (attr r "soc").Value)
              Discharge = child s "discharge" |> Option.map inner
              GridCharge =
                child s "gridCharge"
                |> Option.map (fun g ->
                    { When = inner g
                      Forecast =
                        match attr g "forecast" with
                        | Some "likely" -> Likely
                        | Some "worst" -> Worst
                        | _ -> Cautious
                      Margin = attr g "margin" |> Option.map num |> Option.defaultValue 1.5 })
              ExportPreferred =
                match child s "export" |> Option.bind (fun x -> attr x "prefer") with
                | Some "curtail" -> false
                | _ -> true })

    let whenOf (e: XElement) = child e "when" |> Option.map inner

    let priority =
        match child root "priority" with
        | None -> []
        | Some l ->
            l.Elements()
            |> Seq.map (fun r ->
                let id = (attr r "id").Value
                let kind =
                    match r.Name.LocalName with
                    | "gridCap" ->
                        GridCap((attr r "signal").Value, attr r "floorKw" |> Option.map num |> Option.defaultValue 0.0)
                    | "batteryCharge" -> BatteryCharge
                    | "export" -> Export
                    | _ -> Demand((attr r "class").Value, (attr r "tier").Value)
                { Id = id; Kind = kind; When = whenOf r })
            |> List.ofSeq

    let rules =
        match child root "rules" with
        | None -> []
        | Some rs ->
            rs.Elements(ns + "rule")
            |> Seq.map (fun r ->
                let effect =
                    match child r "skip", child r "limit" with
                    | Some _, _ -> Skip
                    | _, Some l -> Limit(num (attr l "kw").Value)
                    | _ -> Skip
                { Id = (attr r "id").Value
                  Scope = (attr r "scope").Value
                  When = whenOf r
                  Unless = child r "unless" |> Option.map inner
                  Effect = effect })
            |> List.ofSeq

    { Periods = periods
      Signals = signals
      Supply = supply
      Priority = priority
      Rules = rules }

/// Signals and periods every grid former must publish (the common domain).
let builtinSignals =
    set [ "onPeak"; "superOffPeak"; "outage"; "surplusKw"; "solar.kwp"; "month.peakKw"; "battery.soc"; "mustStart" ]

let builtinPeriods = set [ "onPeak"; "superOffPeak"; "outage" ]

let rec private condRefs (c: Cond) =
    match c with
    | All cs
    | Any cs -> cs |> List.collect condRefs
    | Not x -> condRefs x
    | Is s -> [ "signal", s ]
    | Compare(s, _, _) -> [ "signal", s ]
    | During(p, _) -> [ "period", p ]

/// Checks the schema cannot express. Errors reject the document; warnings don't,
/// because an unresolvable reference only makes its preference inert.
let semanticCheck (p: Preferences) =
    let errors = ResizeArray<string>()
    let warnings = ResizeArray<string>()

    // Derived signals must not depend on themselves within a step.
    let rec visit (path: string list) (name: string) =
        if List.contains name path then
            errors.Add(sprintf "derived signal cycle: %s" (String.Join(" -> ", List.rev (name :: path))))
        else
            match p.Signals.TryFind name with
            | Some c ->
                for kind, r in condRefs c do
                    if kind = "signal" then visit (name :: path) r
            | None -> ()

    for name in p.Signals.Keys do
        visit [] name

    let allConds =
        [ yield! p.Signals |> Map.toList |> List.map snd
          yield! p.Priority |> List.choose (fun r -> r.When)
          yield! p.Rules |> List.collect (fun r -> List.choose id [ r.When; r.Unless ])
          match p.Supply with
          | Some s ->
              yield! Option.toList s.Discharge
              yield! s.GridCharge |> Option.map (fun g -> g.When) |> Option.toList
          | None -> () ]

    for c in allConds do
        for kind, r in condRefs c do
            match kind with
            | "signal" when not (builtinSignals.Contains r || p.Signals.ContainsKey r) ->
                warnings.Add(sprintf "signal '%s' is not built in or derived; preferences using it stay inert until it is published" r)
            | "period" when not (builtinPeriods.Contains r || p.Periods.ContainsKey r) ->
                errors.Add(sprintf "period '%s' is not defined" r)
            | _ -> ()

    // The priority is one order: a (class, tier) pair may appear only once.
    p.Priority
    |> List.choose (fun r ->
        match r.Kind with
        | Demand(c, t) -> Some(c, t)
        | _ -> None)
    |> List.countBy id
    |> List.filter (fun (_, n) -> n > 1)
    |> List.iter (fun ((c, t), _) -> errors.Add(sprintf "entry %s/%s appears more than once in the priority order" c t))

    List.ofSeq errors, List.ofSeq warnings

/// Validate, parse and check a document.
let load (xsdPath: string) (xml: string) : LoadResult =
    match validate xsdPath xml with
    | [] ->
        let prefs = parse (XDocument.Parse xml)
        let errors, warnings = semanticCheck prefs
        { Preferences = (if errors.IsEmpty then Some prefs else None)
          Hash = (if errors.IsEmpty then Some(canonicalHash xml) else None)
          Errors = errors
          Warnings = warnings }
    | schemaErrors ->
        { Preferences = None
          Hash = None
          Errors = schemaErrors
          Warnings = [] }

let loadFile xsdPath (path: string) = load xsdPath (File.ReadAllText path)
