/// Procedurally generated households: equipment, occupants, and a year of
/// stochastic behavior, all a pure function of a seed.
module Prefs.Sim.Household

open System
open Prefs.Sim.Weather

type HouseP =
    { UA: float // kW per K
      C: float // kWh per K
      MaxElecKw: float
      CoolSet: float
      HeatSet: float
      GainKw: float }

type WaterP =
    { LitersTank: float
      HeaterKw: float
      LossUA: float }

type FreezerP =
    { C: float
      UA: float
      CompElecKw: float
      COP: float }

type Trip =
    { Depart: int
      Return: int
      Kwh: float }

type EvP =
    { Id: string
      BatteryKwh: float
      ChargerKw: float
      Trips: Trip[] }

type TaskSpec =
    { Class: string
      Created: int
      Earliest: int
      Deadline: int
      Profile: float[]
      Pausable: bool }

type Household =
    { Id: int
      Seed: int
      PvKwp: float
      /// capacity kWh, max kW
      Battery: (float * float) option
      House: HouseP
      Water: WaterP
      Freezer: FreezerP option
      Evs: EvP list
      HasPool: bool
      /// A large discretionary load people start when they want; never deferred.
      HasSauna: bool
      Occupants: int
      HotWaterL: float[]
      BaseLoadKw: float[]
      /// Tasks a person starts (dishwasher, washer) plus the pool pump's daily run.
      /// Dryer tasks are created later, by the washer finishing and a person moving the load.
      Tasks: TaskSpec list
      Outage: bool[]
      /// Ground truth of the hosting calendar, and whether the feed is down that day.
      Hosting: bool[]
      FeedDown: bool[] }

let dishwasherProfile = [| 0.2; 0.2; 1.8; 1.8; 0.2; 0.2; 1.2; 1.2 |]
let washerProfile = [| 0.5; 0.5; 0.3; 0.3 |]
let dryerProfile = [| 4.5; 4.5; 4.5; 4.0 |]

let private pick (r: Random) (xs: 'a list) = xs.[r.Next xs.Length]

type Profile =
    | Standard
    /// A large home where coordination has the most to work with: Sol-Ark 15K
    /// class inverter (12 kW from battery), 30-45 kWh of storage, big PV, two
    /// heat pumps, two EVs, usually a pool and a sauna.
    | Large

let generateWith (profile: Profile) (seed: int) (start: DateTime) (steps: int) : Household =
    let large = (profile = Large)
    let r = Random(seed * 7919 + 17 + (if large then 104729 else 0))
    let days = steps / stepsPerDay
    let occupants = if large then 3 + r.Next 4 else 1 + r.Next 5
    let wfh = r.NextDouble() < 0.35

    let house =
        { UA = (if large then 0.45 + 0.2 * r.NextDouble() else 0.22 + 0.15 * r.NextDouble())
          C = (if large then 10.0 + 6.0 * r.NextDouble() else 4.0 + 4.0 * r.NextDouble())
          MaxElecKw = (if large then 7.0 + 3.0 * r.NextDouble() else 3.0 + 2.0 * r.NextDouble())
          CoolSet = 24.5 + 2.0 * r.NextDouble()
          HeatSet = 19.5 + 1.5 * r.NextDouble()
          GainKw = (if large then 0.8 else 0.4) + 0.15 * float occupants }

    let water =
        { LitersTank = pick r [ 150.0; 190.0; 250.0 ]
          HeaterKw = 4.5
          LossUA = 0.0025 }

    let freezer =
        if r.NextDouble() < (if large then 0.8 else 0.6) then
            Some { C = 0.15; UA = 0.0018; CompElecKw = 0.13; COP = 1.5 }
        else None

    let pv =
        if large then pick r [ 15.0; 17.0; 19.5 ]
        elif r.NextDouble() < 0.25 then 0.0
        else pick r [ 5.0; 6.5; 8.0; 10.0 ]
    let battery =
        if large then Some(pick r [ 30.0; 37.5; 45.0 ], 12.0)
        elif r.NextDouble() < 0.5 then Some(13.5, 5.0)
        else None
    let hasPool = r.NextDouble() < (if large then 0.7 else 0.35)
    let hasSauna = r.NextDouble() < (if large then 0.6 else 0.3)
    let nEv = if large then 2 else pick r [ 0; 0; 0; 1; 1; 2 ]

    let dayStart d = d * stepsPerDay
    let stepOf d (hour: float) = dayStart d + int (hour * 4.0)
    let weekday d = Prefs.Sim.Tariff.isWeekday (start.AddDays(float d))

    // Hot water and uncontrolled load, step by step.
    let hot = Array.zeroCreate steps
    let baseKw = Array.zeroCreate steps
    for d in 0 .. days - 1 do
        let home = wfh || not (weekday d)
        for s in 0 .. stepsPerDay - 1 do
            let h = float s / 4.0
            let i = dayStart d + s
            let shape =
                if h < 6.0 then 0.30
                elif h < 8.5 then 0.75
                elif h < 17.0 then (if home then 0.55 else 0.35)
                elif h < 22.5 then 1.05
                else 0.45
            baseKw.[i] <- (shape + 0.05 * float occupants) * (0.85 + 0.3 * r.NextDouble()) + 0.06 // fridge
            if h >= 6.0 && h < 8.0 then hot.[i] <- float occupants * 40.0 / 8.0 * (0.5 + r.NextDouble())
            elif h >= 18.0 && h < 22.0 then hot.[i] <- float occupants * 25.0 / 16.0 * (0.5 + r.NextDouble())
        // Cooking: 2 kW for 45 minutes around dinner.
        let cook = stepOf d (17.5 + 1.5 * r.NextDouble())
        for k in 0 .. 2 do
            if cook + k < steps then baseKw.[cook + k] <- baseKw.[cook + k] + 2.0

    // Tasks people start.
    let tasks = ResizeArray<TaskSpec>()
    let dishChance = min 0.95 (0.35 + 0.15 * float occupants)
    for d in 0 .. days - 2 do
        if r.NextDouble() < dishChance then
            let c = stepOf d (19.5 + 1.5 * r.NextDouble())
            tasks.Add
                { Class = "deferrable.dishwasher"
                  Created = c
                  Earliest = c
                  Deadline = stepOf (d + 1) 7.0
                  Profile = dishwasherProfile
                  Pausable = false }
        let laundryChance = if weekday d then 0.08 * float occupants else 0.35 + 0.1 * float occupants
        if r.NextDouble() < min 0.9 laundryChance then
            let c =
                if weekday d then stepOf d (17.0 + 2.5 * r.NextDouble())
                else stepOf d (9.0 + 4.0 * r.NextDouble())
            tasks.Add
                { Class = "deferrable.washer"
                  Created = c
                  Earliest = c
                  Deadline = stepOf d 21.0
                  Profile = washerProfile
                  Pausable = false }
        if hasSauna && r.NextDouble() < 2.0 / 7.0 then
            // 6 kW for 75 minutes (pre-heat plus session), starting when someone wants it.
            let c = stepOf d (17.0 + 4.0 * r.NextDouble())
            tasks.Add
                { Class = "thermal.sauna"
                  Created = c
                  Earliest = c
                  Deadline = c + 5
                  Profile = Array.create 5 6.0
                  Pausable = false }
        if hasPool then
            tasks.Add
                { Class = "deferrable.pool"
                  Created = stepOf d 9.0
                  Earliest = stepOf d 9.0
                  Deadline = stepOf d 23.75
                  Profile = Array.create 24 1.5
                  Pausable = true }

    // Cars: weekday commutes unless working from home; some weekend errands.
    let evs =
        [ for k in 1..nEv do
              let trips = ResizeArray<Trip>()
              for d in 0 .. days - 2 do
                  let wfhToday = wfh && k = 1
                  if weekday d && not wfhToday then
                      let dep = stepOf d (6.75 + 1.75 * r.NextDouble())
                      let ret = stepOf d (16.5 + 2.75 * r.NextDouble())
                      trips.Add { Depart = dep; Return = ret; Kwh = (30.0 + 60.0 * r.NextDouble()) * 0.17 }
                  elif r.NextDouble() < 0.5 then
                      let dep = stepOf d (9.0 + 5.0 * r.NextDouble())
                      trips.Add { Depart = dep; Return = dep + 4 + r.Next 16; Kwh = (10.0 + 50.0 * r.NextDouble()) * 0.17 }
              { Id = sprintf "ev%d" k
                BatteryKwh = pick r [ 60.0; 75.0; 82.0 ]
                ChargerKw = pick r [ 7.2; 7.2; 11.0 ]
                Trips = trips.ToArray() } ]

    // Outages: two short ones and one long summer-afternoon storm outage.
    let outage = Array.zeroCreate steps
    let addOutage startStep len =
        for i in startStep .. min (steps - 1) (startStep + len - 1) do
            outage.[i] <- true
    for _ in 1..2 do
        addOutage (r.Next(steps - 20)) (4 + r.Next 9)
    let stormDay = 180 + r.Next 75 // July to mid-September
    addOutage (stepOf stormDay (15.0 + 4.0 * r.NextDouble())) (32 + r.Next 48)

    // Hosting: some households host on Saturday evenings; the calendar feed is sometimes down.
    let hosts = r.NextDouble() < 0.4
    let hosting = Array.zeroCreate steps
    let feedDown = Array.init days (fun _ -> r.NextDouble() < 0.10)
    if hosts then
        for d in 0 .. days - 1 do
            if start.AddDays(float d).DayOfWeek = DayOfWeek.Saturday && r.NextDouble() < 0.5 then
                for i in stepOf d 17.0 .. stepOf d 22.0 do
                    hosting.[i] <- true

    { Id = seed
      Seed = seed
      PvKwp = pv
      Battery = battery
      House = house
      Water = water
      Freezer = freezer
      Evs = evs
      HasPool = hasPool
      HasSauna = hasSauna
      Occupants = occupants
      HotWaterL = hot
      BaseLoadKw = baseKw
      Tasks = tasks |> Seq.sortBy (fun t -> t.Created) |> List.ofSeq
      Outage = outage
      Hosting = hosting
      FeedDown = feedDown }

let generate seed start steps = generateWith Standard seed start steps

/// What the home has, for binding: (device, class, tiers).
let catalog (h: Household) =
    [ yield "house", "thermal.house", [ "min"; "setback"; "comfort"; "precool" ]
      yield "water", "thermal.water", [ "min"; "comfort"; "store" ]
      if h.Freezer.IsSome then yield "freezer", "thermal.freezer", [ "min"; "normal" ]
      for ev in h.Evs do
          yield ev.Id, "ev", [ "min"; "target" ]
      yield "dishwasher", "deferrable.dishwasher", [ "run" ]
      yield "washer", "deferrable.washer", [ "run" ]
      yield "dryer", "deferrable.dryer", [ "run" ]
      if h.HasPool then yield "pool", "deferrable.pool", [ "run" ]
      if h.HasSauna then yield "sauna", "thermal.sauna", [ "run" ] ]
