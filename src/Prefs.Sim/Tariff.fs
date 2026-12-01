/// APS "Time-of-Use 4pm-7pm Weekdays with Demand Charge" (R3-47), residential.
/// Rates from aps.com/demandplan as published in Nov 2026. Billing months are
/// approximated by calendar months; holidays and the basic service charge are
/// ignored (identical for every strategy).
module Prefs.Sim.Tariff

open System

let isSummer (t: DateTime) = t.Month >= 5 && t.Month <= 10
let isWeekday (t: DateTime) = t.DayOfWeek <> DayOfWeek.Saturday && t.DayOfWeek <> DayOfWeek.Sunday

let onPeak (t: DateTime) = isWeekday t && t.Hour >= 16 && t.Hour < 19

/// Winter (November-April bills) weekdays 10am-3pm.
let superOffPeak (t: DateTime) = not (isSummer t) && isWeekday t && t.Hour >= 10 && t.Hour < 15

/// $/kWh
let energyRate (t: DateTime) =
    if isSummer t then (if onPeak t then 0.14227 else 0.05943)
    elif onPeak t then 0.09932
    elif superOffPeak t then 0.03495
    else 0.05938

/// $/kW, applied to the single highest on-peak hour of the month.
let demandRate (month: int) = if month >= 5 && month <= 10 then 19.585 else 13.747

/// ASSUMPTION: export credit, $/kWh. Not taken from the tariff sheet; the same
/// value is used for every strategy, so it shifts totals, not comparisons much.
let exportCredit = 0.07

/// Hours left until on-peak ends (0 outside on-peak).
let onPeakHoursLeft (t: DateTime) =
    if onPeak t then 19.0 - (float t.Hour + float t.Minute / 60.0) else 0.0
