module Prefs.Sim.Program

open System
open System.IO
open Prefs.Core
open Prefs.Sim

let root =
    let rec up (d: DirectoryInfo) =
        if isNull d then Directory.GetCurrentDirectory()
        elif File.Exists(Path.Combine(d.FullName, "schema", "preferences.xsd")) then d.FullName
        else up d.Parent
    up (DirectoryInfo(AppContext.BaseDirectory))

let xsd = Path.Combine(root, "schema", "preferences.xsd")

let loadPolicy name =
    let r = PolicyXml.loadFile xsd (Path.Combine(root, "policies", name))
    for w in r.Warnings do
        printfn "  warning: %s" w
    match r.Preferences with
    | Some p -> p
    | None -> failwithf "%s failed to load:\n%s" name (String.Join("\n", r.Errors))

let validateAll () =
    printfn "== Validation"
    for f in Directory.GetFiles(Path.Combine(root, "policies"), "*.xml") |> Array.sort do
        let r = PolicyXml.loadFile xsd f
        let status =
            match r.Hash with
            | Some h -> sprintf "valid  sha256:%s" (h.Substring(0, 16))
            | None -> "REJECTED"
        printfn "%-34s %s" (Path.GetFileName f) status
        for e in r.Errors do
            printfn "    error: %s" e
        for w in r.Warnings do
            printfn "    warning: %s" w

let bindingReport (prefs: Model.Preferences) (seeds: int list) =
    printfn "\n== Binding the household template to generated homes"
    for s in seeds do
        let h = Household.generate s (DateTime(2026, 1, 1)) (365 * Weather.stepsPerDay)
        let b = Dispatch.bind prefs (Household.catalog h)
        let kit =
            [ (if h.PvKwp > 0.0 then sprintf "%.1f kWp PV" h.PvKwp else "no PV")
              (if h.Battery.IsSome then "battery" else "no battery")
              sprintf "%d EV" h.Evs.Length
              (if h.Freezer.IsSome then "freezer" else "no freezer")
              (if h.HasPool then "pool" else "no pool")
              (if h.HasSauna then "sauna" else "no sauna") ]
        printfn "home %d (%s)" s (String.Join(", ", kit))
        printfn "    vacant entries: %s" (if b.Vacant.IsEmpty then "none" else String.Join(", ", b.Vacant))

let simulate (profile: Household.Profile) (households: int) (years: int list) =
    let policy = loadPolicy "household.xml"
    let firstDraft = loadPolicy "household-first-draft.xml"
    let setback = loadPolicy "household-setback.xml"
    // Ablation: the same document without its grid cap.
    let noCap =
        { policy with
            Priority = policy.Priority |> List.filter (fun r -> match r.Kind with Model.GridCap _ -> false | _ -> true) }
    if profile = Household.Standard then bindingReport policy [ 1; 2; 3 ]

    let cells =
        [| for hs in 1..households do
               for y in years do
                   yield hs, y |]

    printfn "\n== Simulating %d households x %d weather years x 6 strategies (15-minute steps)" households years.Length
    let sw = Diagnostics.Stopwatch.StartNew()

    let results =
        cells
        |> Array.Parallel.map (fun (hs, y) ->
            let w = Weather.generate (1000 + y) 2026
            let h = Household.generateWith profile hs w.Start w.Steps
            let b = Sim.run Sim.Base h w
            let s = Sim.run Sim.Static h w
            let p = Sim.run (Sim.Policy policy) h w
            let nc = Sim.run (Sim.Policy noCap) h w
            let fd = Sim.run (Sim.Policy firstDraft) h w
            let sb = Sim.run (Sim.Policy setback) h w
            h, y, b, s, p, nc, fd, sb)

    printfn "done in %.1fs" sw.Elapsed.TotalSeconds

    let csv = Path.Combine(root, (if profile = Household.Large then "results-large.csv" else "results.csv"))
    use out = new StreamWriter(csv)
    out.WriteLine "household,weather_year,pv_kwp,battery,evs,pool,sauna,strategy,energy,demand,export_credit,total,weighted_outage,outage_unserved_kwh,comfort_degree_hours,missed_tasks,ev_short_trips,import_kwh,avg_monthly_peak_kw"
    for h, y, b, s, p, nc, fd, sb in results do
        for name, (m: Sim.Metrics) in [ "base", b; "static", s; "policy", p; "policy_no_cap", nc; "policy_first_draft", fd; "policy_setback", sb ] do
            out.WriteLine(
                String.Join(
                    ",",
                    [| string h.Id; string y; sprintf "%.1f" h.PvKwp; (if h.Battery.IsSome then "1" else "0"); string h.Evs.Length
                       (if h.HasPool then "1" else "0"); (if h.HasSauna then "1" else "0"); name
                       sprintf "%.2f" m.EnergyCost; sprintf "%.2f" m.DemandCost; sprintf "%.2f" m.ExportCredit
                       sprintf "%.2f" m.Total; sprintf "%.2f" m.WeightedOutage; sprintf "%.2f" m.OutageUnservedKwh
                       sprintf "%.1f" m.ComfortDegreeHours; string m.MissedTasks; string m.EvShortTrips
                       sprintf "%.0f" m.ImportKwh; sprintf "%.2f" m.AvgMonthlyPeakKw |]
                )
            )

    let summarize (label: string) (filter: Household.Household -> bool) =
        let rows = results |> Array.filter (fun (h, _, _, _, _, _, _, _) -> filter h)
        if rows.Length > 0 then
            let avg f = rows |> Array.averageBy f
            let line name (pick: _ -> Sim.Metrics) =
                printfn "  %-7s total $%7.0f  (energy %6.0f, demand %6.0f, export -%5.0f)  peak %4.1f kW  weighted outage %6.1f  comfort %6.1f K-h  missed %4.1f  EV short %4.1f"
                    name (avg (fun r -> (pick r).Total)) (avg (fun r -> (pick r).EnergyCost)) (avg (fun r -> (pick r).DemandCost))
                    (avg (fun r -> (pick r).ExportCredit)) (avg (fun r -> (pick r).AvgMonthlyPeakKw)) (avg (fun r -> (pick r).WeightedOutage))
                    (avg (fun r -> (pick r).ComfortDegreeHours)) (avg (fun r -> float (pick r).MissedTasks)) (avg (fun r -> float (pick r).EvShortTrips))
            printfn "\n%s (%d household-years)" label rows.Length
            line "base" (fun (_, _, b, _, _, _, _, _) -> b)
            line "static" (fun (_, _, _, s, _, _, _, _) -> s)
            line "policy" (fun (_, _, _, _, p, _, _, _) -> p)
            line "no cap" (fun (_, _, _, _, _, nc, _, _) -> nc)
            line "draft 1" (fun (_, _, _, _, _, _, fd, _) -> fd)
            line "setback" (fun (_, _, _, _, _, _, _, sb) -> sb)
            let save f = avg (fun (_, _, b, s, p, _, _, _) -> f b s p)
            printfn "  policy vs base:   $%.0f/yr (%.1f%%)   policy vs static: $%.0f/yr (%.1f%%)"
                (save (fun b _ p -> b.Total - p.Total)) (100.0 * save (fun b _ p -> (b.Total - p.Total) / b.Total))
                (save (fun _ s p -> s.Total - p.Total)) (100.0 * save (fun _ s p -> (s.Total - p.Total) / s.Total))

    summarize "All homes" (fun _ -> true)
    summarize "Battery homes" (fun h -> h.Battery.IsSome)
    summarize "No battery" (fun h -> h.Battery.IsNone)
    summarize "Homes with an EV" (fun h -> not h.Evs.IsEmpty)
    summarize "Homes without an EV" (fun h -> h.Evs.IsEmpty)
    summarize "Pool, no PV" (fun h -> h.HasPool && h.PvKwp = 0.0)
    summarize "Homes with a sauna" (fun h -> h.HasSauna)
    let homes = results |> Array.map (fun (h, _, _, _, _, _, _, _) -> h) |> Array.distinctBy (fun h -> h.Id)
    printfn "\nMix of %d homes: PV %d, battery %d, EV %d, pool %d, freezer %d, sauna %d"
        homes.Length (homes |> Array.filter (fun h -> h.PvKwp > 0.0)).Length (homes |> Array.filter (fun h -> h.Battery.IsSome)).Length
        (homes |> Array.filter (fun h -> not h.Evs.IsEmpty)).Length (homes |> Array.filter (fun h -> h.HasPool)).Length
        (homes |> Array.filter (fun h -> h.Freezer.IsSome)).Length (homes |> Array.filter (fun h -> h.HasSauna)).Length
    printfn "\nWrote %s" csv

[<EntryPoint>]
let main argv =
    match argv with
    | [| "validate" |] ->
        validateAll ()
        0
    | [| "simulate"; n |] ->
        validateAll ()
        simulate Household.Standard (int n) [ 1; 2; 3 ]
        0
    | [| "simulate-large"; n |] ->
        validateAll ()
        simulate Household.Large (int n) [ 1; 2; 3 ]
        0
    | _ ->
        validateAll ()
        simulate Household.Standard 20 [ 1; 2; 3 ]
        0
