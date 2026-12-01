/// One household-year under one strategy. Device physics, demand reporting,
/// allocation (by the policy engine or by static timers), and the bill.
module Prefs.Sim.Sim

open System
open System.Collections.Generic
open Prefs.Core.Model
open Prefs.Core.Logic
open Prefs.Core.Dispatch
open Prefs.Sim.Weather
open Prefs.Sim.Household

type Strategy =
    /// The engine with an empty preference document: today's behavior.
    | Base
    /// What a good installer configures today: timers, setbacks, battery TOU mode.
    | Static
    /// The engine with a preference document.
    | Policy of Preferences

type Metrics =
    { EnergyCost: float
      DemandCost: float
      ExportCredit: float
      Total: float
      WeightedOutage: float
      OutageUnservedKwh: float
      ComfortDegreeHours: float
      MissedTasks: int
      EvShortTrips: int
      ImportKwh: float
      AvgMonthlyPeakKw: float }

/// Evaluation-only weights for unserved energy during outages (per kWh).
/// The policy itself never uses numbers like these; they summarize results.
let outageWeight (cls: string) (tier: string) =
    match cls, tier with
    | "thermal.freezer", "min" -> 10.0
    | "thermal.freezer", _ -> 3.0
    | "thermal.house", "min" -> 10.0
    | "thermal.house", "setback" -> 2.0
    | "thermal.house", _ -> 2.0
    | "thermal.water", "min" -> 3.0
    | "thermal.water", _ -> 1.0
    | "ev", "min" -> 3.0
    | "ev", _ -> 0.5
    | "unclassified", _ -> 2.0
    | "thermal.sauna", _ -> 0.5
    | _ -> 0.5

// ----- Device physics (pure) -----

let private clamp lo hi x = max lo (min hi x)
let coolCop tout = max 2.0 (3.6 - 0.04 * (tout - 35.0))
let heatCop = 3.0

let houseNatural (p: HouseP) t tout ghi =
    t + dtHours * (p.UA * (tout - t) + p.GainKw + 0.0015 * ghi) / p.C

/// Incremental kW for tiers [min; setback; comfort; precool], and whether the house is cooling.
let houseTiers (p: HouseP) t tout ghi (coolSet: float) (heatSet: float) =
    let tn = houseNatural p t tout ghi
    if tn > coolSet - 2.0 then
        let cop = coolCop tout
        let pFor target = clamp 0.0 p.MaxElecKw ((tn - target) * p.C / (cop * dtHours))
        let a, s, b, c = pFor 29.0, pFor (coolSet + 1.5), pFor coolSet, pFor (coolSet - 2.0)
        [ a; s - a; b - s; c - b ], true
    elif tn < heatSet + 1.5 then
        let pFor target = clamp 0.0 p.MaxElecKw ((target - tn) * p.C / (heatCop * dtHours))
        let a, s, b, c = pFor 16.0, pFor (heatSet - 1.5), pFor heatSet, pFor (heatSet + 1.5)
        [ a; s - a; b - s; c - b ], false
    else [ 0.0; 0.0; 0.0; 0.0 ], true

let houseApply (p: HouseP) t tout ghi cooling kw =
    let tn = houseNatural p t tout ghi
    if cooling then tn - kw * coolCop tout * dtHours / p.C else tn + kw * heatCop * dtHours / p.C

let waterCap (p: WaterP) = p.LitersTank * 4.186 / 3600.0

let waterNatural (p: WaterP) t liters inlet =
    let v = min liters p.LitersTank
    let mixed = (t * (p.LitersTank - v) + inlet * v) / p.LitersTank
    mixed - dtHours * p.LossUA * (mixed - 24.0) / waterCap p

let waterTiers (p: WaterP) tn =
    let pFor target = clamp 0.0 p.HeaterKw ((target - tn) * waterCap p / dtHours)
    let a, b, c = pFor 45.0, pFor 52.0, pFor 63.0
    [ a; b - a; c - b ]

let freezerNatural (p: FreezerP) t = t + dtHours * p.UA * (24.0 - t) / p.C

let freezerTiers (p: FreezerP) tn =
    let pFor target = clamp 0.0 p.CompElecKw ((tn - target) * p.C / (p.COP * dtHours))
    let a, b = pFor -12.0, pFor -18.0
    [ a; b - a ]

let evEff = 0.92

type private ActiveTask =
    { Spec: TaskSpec
      Device: string
      mutable Progress: int
      mutable Started: bool }

let private demand dev cls tier natural shape kw must committed =
    { Device = dev
      Class = cls
      Tier = tier
      Natural = natural
      Shape = shape
      Kw = kw
      MustStart = must
      Committed = committed }

/// Simulate one household for one weather year under one strategy.
let run (strategy: Strategy) (h: Household) (w: Year) : Metrics =
    let steps = w.Steps
    let prefs =
        match strategy with
        | Policy p -> p
        | _ -> Prefs.Core.Model.empty

    let pv = Array.init steps (fun i -> pvKw h.PvKwp w.Ghi.[i] w.TempC.[i])
    // Cumulative solar per step, to answer "how much solar is left today".
    let cum = Array.zeroCreate (steps + 1)
    for i in 0 .. steps - 1 do
        cum.[i + 1] <- cum.[i] + pv.[i] * dtHours

    let mutable houseT = h.House.CoolSet - 0.5
    let mutable waterT = 55.0
    let mutable freezerT = -18.0
    let evSoc = h.Evs |> List.map (fun e -> e.BatteryKwh * 0.7) |> Array.ofList
    let evs = Array.ofList h.Evs
    let mutable soc = h.Battery |> Option.map (fun (c, _) -> c * 0.5) |> Option.defaultValue 0.0
    let battEff = 0.95

    let mutable monthPeak = 0.0
    let mutable hourAcc = 0.0
    let mutable energyCost = 0.0
    let mutable demandCost = 0.0
    let mutable exportCredit = 0.0
    let mutable weighted = 0.0
    let mutable outageKwh = 0.0
    let mutable comfort = 0.0
    let mutable missed = 0
    let mutable evShort = 0
    let mutable importKwh = 0.0
    let peaks = ResizeArray<float>()

    let pending = Queue<TaskSpec>(h.Tasks)
    let active = ResizeArray<ActiveTask>()
    let futureDryers = ResizeArray<TaskSpec>()

    let index (t: DateTime) = int ((t - w.Start).TotalMinutes / 15.0)

    for i in 0 .. steps - 1 do
        let t = timeAt w i
        let tout = w.TempC.[i]
        let ghi = w.Ghi.[i]
        let outage = h.Outage.[i]
        // Grid-tied PV without a battery shuts down when the grid is down.
        let pvNow = if outage && h.Battery.IsNone then 0.0 else pv.[i]
        let onPeak = Tariff.onPeak t

        // Month boundary: settle the demand charge.
        if i > 0 && t.Day = 1 && t.Hour = 0 && t.Minute = 0 then
            let prev = t.AddDays(-1.0).Month
            demandCost <- demandCost + monthPeak * Tariff.demandRate prev
            peaks.Add monthPeak
            monthPeak <- 0.0

        // Tasks people started, and dryers created by someone moving the laundry.
        while pending.Count > 0 && pending.Peek().Created <= i do
            let s = pending.Dequeue()
            active.Add { Spec = s; Device = sprintf "%s#%d" (s.Class.Split('.').[1]) s.Created; Progress = 0; Started = false }
        for s in futureDryers |> Seq.filter (fun s -> s.Created <= i) |> List.ofSeq do
            futureDryers.Remove s |> ignore
            active.Add { Spec = s; Device = sprintf "dryer#%d" s.Created; Progress = 0; Started = false }

        // --- Demand reporting: every device describes itself in fill/run terms ---
        let isStatic = strategy = Static
        let weekday = Tariff.isWeekday t
        let summer = Tariff.isSummer t
        let coolSet, heatSet =
            if isStatic && weekday then
                if summer && t.Hour >= 13 && t.Hour < 16 then h.House.CoolSet - 2.0, h.House.HeatSet
                elif summer && onPeak then h.House.CoolSet + 1.5, h.House.HeatSet
                elif (not summer) && onPeak then h.House.CoolSet, h.House.HeatSet - 1.5
                else h.House.CoolSet, h.House.HeatSet
            else h.House.CoolSet, h.House.HeatSet

        let houseKw, cooling = houseTiers h.House houseT tout ghi coolSet heatSet
        let doy = t.DayOfYear
        let inlet = 22.5 + 7.5 * cos (2.0 * Math.PI * float (doy - 200) / 365.0)
        let waterTn = waterNatural h.Water waterT h.HotWaterL.[i] inlet
        let waterKw = waterTiers h.Water waterTn
        let freezerTn = h.Freezer |> Option.map (fun f -> freezerNatural f freezerT)

        let ds = ResizeArray<DemandRecord>()
        ds.Add(demand "plugs" "unclassified" "base" true Fill h.BaseLoadKw.[i] false false)
        List.iter2 (fun tier kw -> ds.Add(demand "house" "thermal.house" tier (tier <> "precool") Fill kw false false)) [ "min"; "setback"; "comfort"; "precool" ] houseKw
        let waterOff = isStatic && onPeak // installer's timer: hard off on-peak
        if not waterOff then
            List.iter2 (fun tier kw -> ds.Add(demand "water" "thermal.water" tier (tier <> "store") Fill kw false false)) [ "min"; "comfort"; "store" ] waterKw
        match h.Freezer, freezerTn with
        | Some f, Some tn ->
            List.iter2 (fun tier kw -> ds.Add(demand "freezer" "thermal.freezer" tier true Fill kw false false)) [ "min"; "normal" ] (freezerTiers f tn)
        | _ -> ()

        for k in 0 .. evs.Length - 1 do
            let ev = evs.[k]
            let away = ev.Trips |> Array.exists (fun tr -> tr.Depart <= i && i < tr.Return)
            if not away then
                let next = ev.Trips |> Array.tryFind (fun tr -> tr.Depart > i)
                let need = max 0.0 (0.4 * ev.BatteryKwh - evSoc.[k])
                let mustMin =
                    match next with
                    | Some tr -> need > 0.0 && need / (ev.ChargerKw * evEff) >= float (tr.Depart - i) * dtHours - 0.75
                    | None -> false
                let minKw = if mustMin then min ev.ChargerKw (need / evEff / dtHours) else 0.0
                let targetKw = max 0.0 (min (ev.ChargerKw - minKw) (max 0.0 (0.8 * ev.BatteryKwh - evSoc.[k]) / evEff / dtHours - minKw))
                let staticWindow = t.Hour >= 23 || t.Hour < 5
                ds.Add(demand ev.Id "ev" "min" true Fill minKw mustMin false)
                if not isStatic || staticWindow then ds.Add(demand ev.Id "ev" "target" true Fill targetKw false false)

        for a in active do
            if i >= a.Spec.Earliest && a.Progress < a.Spec.Profile.Length then
                let len = a.Spec.Profile.Length
                let must =
                    if a.Spec.Pausable then len - a.Progress >= a.Spec.Deadline - i
                    else i >= a.Spec.Deadline - len
                let committed = a.Started && not a.Spec.Pausable
                // Installer/owner habit: delay-start the washer, dryer and dishwasher past 7 PM on weekdays.
                let delayStart =
                    isStatic && onPeak && not a.Started
                    && (a.Spec.Class = "deferrable.washer" || a.Spec.Class = "deferrable.dryer" || a.Spec.Class = "deferrable.dishwasher")
                if not delayStart then
                    ds.Add(demand a.Device a.Spec.Class "run" true Run a.Spec.Profile.[a.Progress] must committed)

        let demands = List.ofSeq ds

        // --- Allocation ---
        let battery =
            h.Battery |> Option.map (fun (c, m) -> { CapacityKwh = c; MaxKw = m; SocKwh = soc; Efficiency = battEff })

        let allow = Dictionary<string * string, float>()
        let mutable gridIn = 0.0
        let mutable exportKw = 0.0
        let mutable battIn = 0.0
        let mutable battOut = 0.0
        let unserved = ResizeArray<DemandRecord * float>()

        match strategy with
        | Base
        | Policy _ ->
            let dayIdx = i / stepsPerDay
            let env =
                { Time = t
                  Step = TimeSpan.FromMinutes 15.0
                  Signal =
                    fun name ->
                        match name with
                        | "onPeak" -> Some(if onPeak then 1.0 else 0.0)
                        | "superOffPeak" -> Some(if Tariff.superOffPeak t then 1.0 else 0.0)
                        | "outage" -> Some(if outage then 1.0 else 0.0)
                        | "month.peakKw" -> Some monthPeak
                        | "solar.kwp" -> Some h.PvKwp
                        | "battery.soc" -> h.Battery |> Option.map (fun (c, _) -> soc / c)
                        | _ -> None
                  BuiltinPeriod =
                    fun name ->
                        match name with
                        | "onPeak" -> Some(fun x -> kOfBool (Tariff.onPeak x))
                        | "superOffPeak" -> Some(fun x -> kOfBool (Tariff.superOffPeak x))
                        | "outage" -> Some(fun x -> if x > t then U else kOfBool h.Outage.[index x])
                        | _ -> None
                  Feed =
                    fun feed ->
                        match feed with
                        | "calendar:hosting" ->
                            Some(fun x ->
                                let j = index x
                                if j < 0 || j >= steps || h.FeedDown.[j / stepsPerDay] then U
                                else kOfBool h.Hosting.[j])
                        | _ -> None }

            let dayEnd = min steps ((dayIdx + 1) * stepsPerDay)
            let remainingActual = cum.[dayEnd] - cum.[i]
            let solarRemaining level =
                w.Forecast.[dayIdx]
                |> Option.map (fun f ->
                    let lv =
                        match level with
                        | Likely -> 1.0
                        | Cautious -> 0.75
                        | Worst -> 0.5
                    remainingActual * f * lv)
            let hoursTo19 = max 0.0 (19.0 - (float t.Hour + float t.Minute / 60.0))

            let input =
                { Env = env
                  DtHours = dtHours
                  PvKw = pvNow
                  Outage = outage
                  Battery = battery
                  DischargeHoursLeft = Tariff.onPeakHoursLeft t
                  SolarRemainingKwh = solarRemaining
                  ExpectedUseKwh = 2.0 * hoursTo19 }

            let res = dispatch prefs input demands
            for a in res.Allowances do
                allow.[(a.Device, a.Tier)] <- a.Kw
            gridIn <- res.GridImportKw
            exportKw <- res.ExportKw
            battIn <- res.BatteryChargeKw
            battOut <- res.BatteryDischargeKw
            unserved.AddRange res.Unserved

        | Static ->
            // Uncoordinated: every natural demand draws. Battery in TOU mode.
            let natural = demands |> List.filter (fun d -> d.Natural)
            let load = natural |> List.sumBy (fun d -> d.Kw)
            let reserve =
                match h.Battery with
                | Some(c, _) when not outage -> 0.2 * c
                | _ -> 0.0
            let battMax =
                match h.Battery with
                | Some(_, m) when outage || onPeak -> min m (max 0.0 (soc - reserve) * battEff / dtHours)
                | _ -> 0.0
            // Large inverters (Sol-Ark class) run time-of-use plus peak shaving: cover all
            // on-peak load while the battery is above half, then shave only above 3 kW.
            let shaveFloor =
                match h.Battery with
                | Some(c, m) when m >= 10.0 && onPeak && not outage && soc < 0.5 * c -> 3.0
                | _ -> 0.0
            if outage && load > pvNow + battMax + 1e-9 then
                // The backup inverter overloads: nothing is served this step.
                for d in natural do
                    unserved.Add(d, d.Kw)
                let room =
                    match h.Battery with
                    | Some(c, m) -> min m (max 0.0 (c - soc) / battEff / dtHours)
                    | None -> 0.0
                battIn <- min pvNow room
            else
                for d in natural do
                    allow.[(d.Device, d.Tier)] <- d.Kw
                let fromPv = min pvNow load
                let fromBatt = min battMax (max 0.0 (load - fromPv - shaveFloor))
                battOut <- fromBatt
                gridIn <- if outage then 0.0 else load - fromPv - fromBatt
                let spare = pvNow - fromPv
                let room =
                    match h.Battery with
                    | Some(c, m) -> max 0.0 (min m (max 0.0 (c - soc) / battEff / dtHours) - fromBatt)
                    | None -> 0.0
                battIn <- min spare room
                exportKw <- if outage then 0.0 else spare - battIn

        // --- Apply allowances to devices ---
        let got dev tier =
            match allow.TryGetValue((dev, tier)) with
            | true, v -> v
            | _ -> 0.0

        let houseKwGot = got "house" "min" + got "house" "setback" + got "house" "comfort" + got "house" "precool"
        houseT <- houseApply h.House houseT tout ghi cooling houseKwGot
        waterT <- waterTn + (got "water" "min" + got "water" "comfort" + got "water" "store") * dtHours / waterCap h.Water
        match h.Freezer, freezerTn with
        | Some f, Some tn -> freezerT <- tn - (got "freezer" "min" + got "freezer" "normal") * f.COP * dtHours / f.C
        | _ -> ()

        for k in 0 .. evs.Length - 1 do
            let ev = evs.[k]
            evSoc.[k] <- min ev.BatteryKwh (evSoc.[k] + (got ev.Id "min" + got ev.Id "target") * evEff * dtHours)
            for tr in ev.Trips do
                if tr.Depart = i && evSoc.[k] < tr.Kwh + 0.1 * ev.BatteryKwh then evShort <- evShort + 1
                if tr.Return = i then evSoc.[k] <- max 0.0 (evSoc.[k] - tr.Kwh)

        for a in active do
            if i >= a.Spec.Earliest && a.Progress < a.Spec.Profile.Length then
                let need = a.Spec.Profile.[a.Progress]
                if got a.Device "run" >= need - 1e-6 then
                    a.Progress <- a.Progress + 1
                    a.Started <- true
                    if a.Progress = a.Spec.Profile.Length then
                        if i > a.Spec.Deadline then missed <- missed + 1
                        if a.Spec.Class = "deferrable.washer" then
                            // A person moves the load: soon if awake, else next morning.
                            let created =
                                if t.Hour >= 7 && t.Hour < 22 then i + 1 + (h.Seed * 31 + i) % 6
                                else ((i / stepsPerDay) + (if t.Hour >= 22 then 1 else 0)) * stepsPerDay + 32
                            futureDryers.Add
                                { Class = "deferrable.dryer"
                                  Created = created
                                  Earliest = created
                                  Deadline = created + 20
                                  Profile = dryerProfile
                                  Pausable = false }
        active.RemoveAll(fun a -> a.Progress >= a.Spec.Profile.Length) |> ignore

        // --- Battery, bill, and outcomes ---
        soc <- soc + (battIn * battEff - battOut / battEff) * dtHours
        match h.Battery with
        | Some(c, _) -> soc <- max 0.0 (min c soc)
        | None -> ()

        energyCost <- energyCost + gridIn * dtHours * Tariff.energyRate t
        exportCredit <- exportCredit + exportKw * dtHours * Tariff.exportCredit
        importKwh <- importKwh + gridIn * dtHours
        if onPeak then
            hourAcc <- hourAcc + gridIn
            if t.Minute = 45 then
                monthPeak <- max monthPeak (hourAcc / 4.0)
                hourAcc <- 0.0

        if outage then
            for d, kw in unserved do
                weighted <- weighted + kw * dtHours * outageWeight d.Class d.Tier
                outageKwh <- outageKwh + kw * dtHours
        else
            if houseT > h.House.CoolSet + 0.5 then comfort <- comfort + (houseT - h.House.CoolSet - 0.5) * dtHours
            if houseT < h.House.HeatSet - 0.5 then comfort <- comfort + (h.House.HeatSet - 0.5 - houseT) * dtHours

    let lastMonth = (timeAt w (steps - 1)).Month
    demandCost <- demandCost + monthPeak * Tariff.demandRate lastMonth
    peaks.Add monthPeak

    { EnergyCost = energyCost
      DemandCost = demandCost
      ExportCredit = exportCredit
      Total = energyCost + demandCost - exportCredit
      WeightedOutage = weighted
      OutageUnservedKwh = outageKwh
      ComfortDegreeHours = comfort
      MissedTasks = missed
      EvShortTrips = evShort
      ImportKwh = importKwh
      AvgMonthlyPeakKw = Seq.average peaks }
