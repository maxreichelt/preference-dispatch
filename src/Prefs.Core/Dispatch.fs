/// Binding and dispatch: the preference document plus declared demands in,
/// allowances out. Allocation is arithmetic on the owner's priority order; the
/// dispatcher never models a device's internals and adds no priorities.
module Prefs.Core.Dispatch

open System
open Prefs.Core.Model
open Prefs.Core.Logic

/// The two shapes of demand. Devices translate their own state into these.
type Shape =
    /// Reach a tier of the device's own state; any power up to Kw; interruptible.
    | Fill
    /// Run the next phase of a task; all of Kw or nothing.
    | Run

type DemandRecord =
    { Device: string
      Class: string
      Tier: string
      /// Part of what the device does by default (the base). Optional tiers,
      /// such as pre-cooling, exist only when a priority entry asks for them.
      Natural: bool
      Shape: Shape
      Kw: float
      /// Deadline pressure: rules with `unless mustStart` stop applying, and the cap is ignored.
      MustStart: bool
      /// A non-pausable task already running: it physically must continue.
      Committed: bool }

type Battery =
    { CapacityKwh: float
      MaxKw: float
      SocKwh: float
      /// One-way efficiency, applied on charge and on discharge.
      Efficiency: float }

type StepInput =
    { Env: Env
      DtHours: float
      PvKw: float
      Outage: bool
      Battery: Battery option
      /// Hours left in the current discharge window (used to spread discharge).
      DischargeHoursLeft: float
      /// Solar still expected today at each forecast level (None = forecast unavailable).
      SolarRemainingKwh: ForecastLevel -> float option
      /// Expected household use from now until the next discharge window ends.
      ExpectedUseKwh: float }

type Allowance =
    { Device: string
      Tier: string
      Kw: float }

type StepResult =
    { Allowances: Allowance list
      GridImportKw: float
      ExportKw: float
      CurtailKw: float
      BatteryChargeKw: float
      BatteryDischargeKw: float
      /// Natural demand that could not be met, per record (kW).
      Unserved: (DemandRecord * float) list
      /// Entry ids whose condition held this step (for explanation and replay).
      ActiveEntries: string list }

// ----- Binding: preferences (ideal) x enrolled devices (system) -----

type Binding =
    { /// Entries with no device behind them: vacant and skipped.
      Vacant: string list
      /// (device, tier) pairs with no entry: they run at the base default.
      Unranked: (string * string) list }

/// Bind the priority order to what a home actually has. Reported, never an error.
let bind (prefs: Preferences) (catalog: (string * string * string list) list) =
    let demandEntries =
        prefs.Priority
        |> List.choose (fun r ->
            match r.Kind with
            | Demand(c, t) -> Some(r.Id, c, t)
            | _ -> None)

    let has (cls, tier) =
        catalog |> List.exists (fun (_, devCls, tiers) -> classMatches cls devCls && List.contains tier tiers)

    let vacant = demandEntries |> List.filter (fun (_, c, t) -> not (has (c, t))) |> List.map (fun (id, _, _) -> id)

    let unranked =
        [ for dev, devCls, tiers in catalog do
              for tier in tiers do
                  if not (demandEntries |> List.exists (fun (_, c, t) -> classMatches c devCls && t = tier)) then
                      yield dev, tier ]

    { Vacant = vacant; Unranked = unranked }

// ----- Dispatch -----

let private withSignals (env: Env) (overrides: (string * float) list) =
    let m = Map.ofList overrides
    { env with
        Signal =
            fun name ->
                match m.TryFind name with
                | Some v -> Some v
                | None -> env.Signal name }

let private entryIndex (prefs: Preferences) (d: DemandRecord) =
    prefs.Priority
    |> List.tryFindIndex (fun r ->
        match r.Kind with
        | Demand(c, t) -> classMatches c d.Class && t = d.Tier
        | _ -> false)

let private eps = 1e-9

/// One step of dispatch. Pure: same inputs, same allowances.
let dispatch (prefs: Preferences) (inp: StepInput) (demands: DemandRecord list) : StepResult =
    let dt = inp.DtHours
    let supply = prefs.Supply
    let explicitSupply = supply.IsSome

    // --- What the supply side offers this step (the grid former's own preferences) ---
    let reserveKwh =
        match inp.Battery, supply |> Option.bind (fun s -> s.ReserveSoc) with
        | Some b, Some r when not inp.Outage -> r * b.CapacityKwh
        | _ -> 0.0

    let dischargeAllowed =
        inp.Outage
        || match supply |> Option.bind (fun s -> s.Discharge) with
           | None -> true // grid former default: self-consumption, any time
           | Some c -> eval prefs inp.Env c = T

    let usableKwh =
        match inp.Battery with
        | Some b -> max 0.0 (b.SocKwh - reserveKwh) * b.Efficiency
        | None -> 0.0

    let battBudget =
        match inp.Battery with
        | Some b when dischargeAllowed -> min b.MaxKw (usableKwh / dt)
        | _ -> 0.0

    // Spread discharge across the remaining window so the battery lasts to its end.
    let battFirst0 =
        if inp.Outage || not explicitSupply || inp.DischargeHoursLeft <= 0.0 then battBudget
        else min battBudget (usableKwh / max inp.DischargeHoursLeft dt)

    let mutable pv = inp.PvKw
    let mutable battFirst = battFirst0
    let mutable battRest = battBudget - battFirst0
    let mutable grid = 0.0
    let mutable battOut = 0.0
    let gridOpen = not inp.Outage

    // The cap's value is known up front, so every demand can prefer the battery
    // over import above it. Only entries after the cap are forbidden to exceed it.
    let capAt =
        prefs.Priority
        |> List.tryPick (fun r ->
            match r.Kind with
            | GridCap(signal, floorKw) when holds prefs inp.Env r.When ->
                inp.Env.Signal signal |> Option.map (fun v -> max floorKw v)
            | _ -> None)
    let mutable afterCap = false

    /// Draw kw for one demand. Sources: solar, spread battery, grid up to the cap,
    /// rest of battery, grid above the cap (never for entries after the cap).
    let take (kw: float) (exempt: bool) (allOrNothing: bool) =
        if kw <= eps then 0.0
        else
            let capRoom =
                if not gridOpen then 0.0
                else
                    match capAt with
                    | Some c -> max 0.0 (c - grid)
                    | None -> Double.PositiveInfinity
            let overRoom =
                if gridOpen && (exempt || not afterCap) then Double.PositiveInfinity else 0.0
            let available = pv + battFirst + capRoom + battRest + overRoom

            if allOrNothing && available + eps < kw then 0.0
            else
                let mutable need = kw
                let draw (avail: float) =
                    let x = min need avail
                    need <- need - x
                    x
                let a = draw pv
                pv <- pv - a
                let b = draw battFirst
                battFirst <- battFirst - b
                battOut <- battOut + b
                let c = draw capRoom
                grid <- grid + c
                let d = draw battRest
                battRest <- battRest - d
                battOut <- battOut + d
                let e = draw overRoom
                grid <- grid + e
                kw - need

    let allowances = ResizeArray<Allowance>()
    let unserved = ResizeArray<DemandRecord * float>()
    let active = ResizeArray<string>()

    let grant (d: DemandRecord) (requested: float) (got: float) =
        if got > eps then allowances.Add { Device = d.Device; Tier = d.Tier; Kw = got }
        if d.Natural && requested - got > 1e-6 then unserved.Add(d, requested - got)

    let ranked, unranked =
        demands |> List.partition (fun d -> not d.Committed && (entryIndex prefs d).IsSome)

    // 1. Committed tasks and unranked natural demand: the base. Uncoordinated loads
    //    draw as one block; if supply can't carry the block, it all fails (a trip).
    let committed = unranked |> List.filter (fun d -> d.Committed)
    for d in committed do
        grant d d.Kw (take d.Kw true true)

    let baseBlock = unranked |> List.filter (fun d -> not d.Committed && d.Natural)
    let blockKw = baseBlock |> List.sumBy (fun d -> d.Kw)
    let blockGot = take blockKw true true
    for d in baseBlock do
        grant d d.Kw (if blockGot > eps then d.Kw else 0.0)

    // 2. The priority order, first to last.
    let mutable batteryEntrySeen = false

    let chargeBattery (fromGridAllowed: bool) =
        match inp.Battery with
        | Some b ->
            let roomKw = max 0.0 (b.CapacityKwh - b.SocKwh) / b.Efficiency / dt
            let maxIn = max 0.0 (min b.MaxKw roomKw - battOut)
            let fromPv = min pv maxIn
            pv <- pv - fromPv
            let fromGrid =
                if fromGridAllowed && gridOpen then
                    let capRoom =
                        match capAt with
                        | Some c when afterCap -> max 0.0 (c - grid)
                        | _ -> Double.PositiveInfinity
                    min (maxIn - fromPv) capRoom
                else 0.0
            grid <- grid + fromGrid
            fromPv + fromGrid
        | None -> 0.0

    let mutable battIn = 0.0
    let mutable exportedEarly = 0.0

    for idx, entry in List.indexed prefs.Priority do
        let env = withSignals inp.Env [ "surplusKw", pv ]
        let on = holds prefs env entry.When
        if on then active.Add entry.Id

        match entry.Kind with
        | GridCap _ ->
            // After this entry, import may not exceed the cap (an unknown cap signal leaves it inert).
            if on && capAt.IsSome then afterCap <- true
        | BatteryCharge ->
            batteryEntrySeen <- true
            if on then
                let gridCharge =
                    match supply |> Option.bind (fun s -> s.GridCharge), inp.Battery with
                    | Some g, Some b when eval prefs env g.When = T ->
                        match inp.SolarRemainingKwh g.Forecast with
                        | Some solar ->
                            let gap = max 0.0 (b.CapacityKwh - b.SocKwh)
                            solar < g.Margin * (gap + inp.ExpectedUseKwh)
                        | None -> false // forecast unknown: don't act on it
                    | _ -> false
                battIn <- battIn + chargeBattery gridCharge
        | Export ->
            // Solar still unused here is exported; entries after this one get none of it.
            if on && gridOpen then
                exportedEarly <- exportedEarly + pv
                pv <- 0.0
        | Demand _ ->
            for d in ranked |> List.filter (fun d -> entryIndex prefs d = Some idx) do
                if not on then grant d d.Kw 0.0
                else
                    let denv = withSignals env [ "mustStart", (if d.MustStart then 1.0 else 0.0) ]
                    let rules = prefs.Rules |> List.filter (fun r -> classMatches r.Scope d.Class && ruleActive prefs denv r)
                    let kw =
                        rules
                        |> List.fold
                            (fun kw r ->
                                match r.Effect with
                                | Skip -> 0.0
                                | Limit l -> min kw l)
                            d.Kw
                    let got = take kw d.MustStart (d.Shape = Run)
                    grant d d.Kw got

    // Natural tiers whose entry condition was false
    // were granted 0 above; optional tiers with no entry are dropped.

    // 3. Grid-former default: charge from leftover solar if the owner placed no entry for it.
    if not batteryEntrySeen then battIn <- battIn + chargeBattery false

    // 4. Whatever solar is left goes out, or is curtailed.
    let exportPreferred = supply |> Option.map (fun s -> s.ExportPreferred) |> Option.defaultValue true
    let exportKw = exportedEarly + (if exportPreferred && gridOpen then pv else 0.0)

    { Allowances = List.ofSeq allowances
      GridImportKw = grid
      ExportKw = exportKw
      CurtailKw = pv - (exportKw - exportedEarly)
      BatteryChargeKw = battIn
      BatteryDischargeKw = battOut
      Unserved = List.ofSeq unserved
      ActiveEntries = List.ofSeq active }
