/// Three-valued condition evaluation over signals and periods.
/// Pure: the same environment always gives the same answer.
module Prefs.Core.Logic

open System
open Prefs.Core.Model

let kNot =
    function
    | T -> F
    | F -> T
    | U -> U

let kAnd a b =
    match a, b with
    | F, _
    | _, F -> F
    | T, T -> T
    | _ -> U

let kOr a b =
    match a, b with
    | T, _
    | _, T -> T
    | F, F -> F
    | _ -> U

let kOfBool b = if b then T else F

/// Everything a condition may look at. Signals are numbers (booleans are 0/1);
/// a missing signal is unknown. Periods answer per time, possibly unknown.
type Env =
    { Time: DateTime
      Step: TimeSpan
      Signal: string -> float option
      /// Built-in periods from the common domain (tariff windows, outages).
      BuiltinPeriod: string -> (DateTime -> K) option
      /// External period feeds (calendar, manual switch); None = no such feed.
      Feed: string -> (DateTime -> K) option }

let private inWindow (startMin, endMin) (t: DateTime) =
    let m = t.Hour * 60 + t.Minute
    if startMin <= endMin then m >= startMin && m < endMin
    else m >= startMin || m < endMin // wraps past midnight

let recurringAt (r: Recurring) (t: DateTime) =
    let dayOk = r.Days |> Option.forall (fun d -> d.Contains t.DayOfWeek)
    let monthOk = r.Months |> Option.forall (fun m -> m.Contains t.Month)
    let winOk = r.Window |> Option.forall (fun w -> inWindow w t)
    dayOk && monthOk && winOk

let rec private periodAt (prefs: Preferences) (env: Env) (name: string) : (DateTime -> K) =
    match env.BuiltinPeriod name with
    | Some f -> f
    | None ->
        match prefs.Periods.TryFind name with
        | Some(Recurring r) -> fun t -> kOfBool (recurringAt r t)
        | Some(External feed) ->
            match env.Feed feed with
            | Some f -> f
            | None -> fun _ -> U // feed missing: unknown, never false
        | None -> fun _ -> U // undefined period: unknown (validator warns)

let private cmp op (a: float) (b: float) =
    match op with
    | Lt -> a < b
    | Le -> a <= b
    | Gt -> a > b
    | Ge -> a >= b
    | Eq -> abs (a - b) < 1e-9

/// Evaluate a condition. Derived signals are expanded (acyclicity is checked at load).
let rec eval (prefs: Preferences) (env: Env) (c: Cond) : K =
    match c with
    | All cs -> cs |> List.fold (fun acc x -> kAnd acc (eval prefs env x)) T
    | Any cs -> cs |> List.fold (fun acc x -> kOr acc (eval prefs env x)) F
    | Not x -> kNot (eval prefs env x)
    | Is name ->
        match prefs.Signals.TryFind name with
        | Some derived -> eval prefs env derived
        | None ->
            match env.Signal name with
            | Some v -> kOfBool (v <> 0.0)
            | None -> U
    | Compare(name, op, value) ->
        match env.Signal name with
        | Some v -> kOfBool (cmp op v value)
        | None -> U
    | During(name, before) ->
        let at = periodAt prefs env name
        match before with
        | None -> at env.Time
        | Some minutes ->
            // True when not yet in the period and it starts within `minutes`.
            let now = at env.Time
            let steps = max 1 (int (float minutes / env.Step.TotalMinutes))
            let ahead =
                [ 1..steps ]
                |> List.fold (fun acc k -> kOr acc (at (env.Time + TimeSpan.FromTicks(env.Step.Ticks * int64 k)))) F
            kAnd (kNot now) ahead

/// A preference applies only if its condition is true under every completion of the unknowns.
let holds prefs env (c: Cond option) =
    match c with
    | None -> true
    | Some c -> eval prefs env c = T

/// A rule is active when `when` holds and `unless` is definitely false.
let ruleActive prefs env (r: Rule) =
    let w = r.When |> Option.map (eval prefs env) |> Option.defaultValue T
    let u = r.Unless |> Option.map (eval prefs env) |> Option.defaultValue F
    kAnd w (kNot u) = T
