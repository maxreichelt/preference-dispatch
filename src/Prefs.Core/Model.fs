/// The preference model: what a preference document says, as data.
/// Mirrors schema/preferences.xsd. Nothing here evaluates anything.
module Prefs.Core.Model

open System

/// Three-valued truth (Kleene). Unknown never becomes True through negation.
type K =
    | T
    | F
    | U

type Op =
    | Lt
    | Le
    | Gt
    | Ge
    | Eq

type Cond =
    | All of Cond list
    | Any of Cond list
    | Not of Cond
    /// Inside the named period, or (with Before) within N minutes ahead of its start.
    | During of period: string * before: int option
    /// A boolean signal, built in or derived.
    | Is of signal: string
    | Compare of signal: string * Op * float

type Recurring =
    { Days: Set<DayOfWeek> option
      Months: Set<int> option
      /// Minutes after midnight; a window may wrap past midnight.
      Window: (int * int) option }

type PeriodDef =
    | Recurring of Recurring
    | External of feed: string

type ForecastLevel =
    | Likely
    | Cautious
    | Worst

type GridCharge =
    { When: Cond
      Forecast: ForecastLevel
      Margin: float }

type Supply =
    { ReserveSoc: float option
      /// When the battery may discharge outside an outage. None = grid former default.
      Discharge: Cond option
      GridCharge: GridCharge option
      ExportPreferred: bool }

type EntryKind =
    | Demand of cls: string * tier: string
    | GridCap of signal: string * floorKw: float
    | BatteryCharge
    /// Export whatever solar is still unused at this point in the order.
    | Export

type Entry =
    { Id: string
      Kind: EntryKind
      When: Cond option }

type Effect =
    | Skip
    | Limit of kw: float

type Rule =
    { Id: string
      Scope: string
      When: Cond option
      Unless: Cond option
      Effect: Effect }

/// A preference document: an additive overlay on the specification's base.
type Preferences =
    { Periods: Map<string, PeriodDef>
      Signals: Map<string, Cond>
      Supply: Supply option
      Priority: Entry list
      Rules: Rule list }

/// The empty document. Means: base only, today's behavior.
let empty =
    { Periods = Map.empty
      Signals = Map.empty
      Supply = None
      Priority = []
      Rules = [] }

/// Class paths form a tree; a scope matches itself and everything beneath it.
let classMatches (scope: string) (cls: string) =
    cls = scope || cls.StartsWith(scope + ".", StringComparison.Ordinal)
