/// Synthetic weather for a hot desert climate (Phoenix-like), as a pure function
/// of a seed. Temperatures, irradiance, and a daily solar forecast with error.
module Prefs.Sim.Weather

open System

let stepsPerDay = 96
let dtHours = 0.25

type Year =
    { Start: DateTime
      Steps: int
      TempC: float[]
      /// Global horizontal irradiance, W/m2.
      Ghi: float[]
      /// Per day: forecast error multiplier on actual solar (None = forecast unavailable).
      Forecast: float option[] }

let gauss (r: Random) =
    let u1 = 1.0 - r.NextDouble()
    let u2 = r.NextDouble()
    sqrt (-2.0 * log u1) * cos (2.0 * Math.PI * u2)

let private latitude = 33.45 * Math.PI / 180.0

/// Clear-sky GHI from solar geometry. Local standard time; solar noon about 12:28.
let private clearSky (doy: int) (hourOfDay: float) =
    let decl = 23.44 * Math.PI / 180.0 * sin (2.0 * Math.PI * float (284 + doy) / 365.0)
    let hourAngle = (hourOfDay - 12.47) * 15.0 * Math.PI / 180.0
    let sinAlt = sin latitude * sin decl + cos latitude * cos decl * cos hourAngle
    if sinAlt <= 0.0 then 0.0 else 1040.0 * Math.Pow(sinAlt, 1.15)

let generate (seed: int) (year: int) : Year =
    let r = Random(seed)
    let start = DateTime(year, 1, 1)
    let days = if DateTime.IsLeapYear year then 366 else 365
    let steps = days * stepsPerDay
    let temp = Array.zeroCreate steps
    let ghi = Array.zeroCreate steps
    let forecast = Array.zeroCreate days
    let mutable anomaly = 0.0

    for d in 0 .. days - 1 do
        let doy = d + 1
        let season = cos (2.0 * Math.PI * float (doy - 200) / 365.0)
        anomaly <- 0.7 * anomaly + 1.8 * gauss r
        let tMax = 30.5 + 11.0 * season + anomaly
        let tMin = 18.3 + 10.7 * season + 0.8 * anomaly
        let month = start.AddDays(float d).Month
        let cloudChance =
            if month >= 7 && month <= 9 then 0.30
            elif month = 12 || month <= 2 then 0.20
            else 0.08
        let cloudy = r.NextDouble() < cloudChance
        let dayClear = if cloudy then 0.30 + 0.40 * r.NextDouble() else 0.93 + 0.07 * r.NextDouble()
        forecast.[d] <- (if r.NextDouble() < 0.03 then None else Some(max 0.3 (1.0 + 0.15 * gauss r)))

        for s in 0 .. stepsPerDay - 1 do
            let h = float s * dtHours + dtHours / 2.0
            // Diurnal shape: minimum near 06:00, maximum near 16:00.
            let shape =
                if h >= 6.0 && h <= 16.0 then 0.5 - 0.5 * cos (Math.PI * (h - 6.0) / 10.0)
                elif h > 16.0 then 0.5 + 0.5 * cos (Math.PI * (h - 16.0) / 14.0)
                else 0.5 + 0.5 * cos (Math.PI * (h + 8.0) / 14.0)
            let i = d * stepsPerDay + s
            temp.[i] <- tMin + (tMax - tMin) * shape
            let passing = if cloudy then 0.85 + 0.3 * r.NextDouble() else 1.0
            ghi.[i] <- clearSky doy h * min 1.0 (dayClear * passing)

    { Start = start; Steps = steps; TempC = temp; Ghi = ghi; Forecast = forecast }

/// PV output (kW AC) for a system of kwp, with temperature derating.
let pvKw (kwp: float) (ghi: float) (tempC: float) =
    if kwp <= 0.0 || ghi <= 0.0 then 0.0
    else
        let cell = tempC + 25.0 * ghi / 1000.0
        kwp * ghi / 1000.0 * 0.94 * (1.0 - 0.004 * (cell - 25.0))

let timeAt (y: Year) (i: int) = y.Start.AddMinutes(15.0 * float i)
