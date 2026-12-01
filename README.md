# Preferences, Not Commands: draft schema, evaluator and simulator

An owner-authored preference document for coordinating home energy devices,
with a reference evaluator and a simulator that compares it with today's
behavior and with a good static installer setup on APS's demand-charge plan.

## Layout

| Path | What it is |
| --- | --- |
| `schema/preferences.xsd` | Document schema, namespace `urn:prefs:policy` |
| `policies/empty.xml` | The empty policy: base only, today's behavior |
| `policies/household.xml` | Portable household template used for every simulated home |
| `policies/household-setback.xml` | Same, but full comfort ranks after the grid cap (accepts on-peak setback, as static rules do) |
| `policies/household-first-draft.xml` | The template before simulation exposed its pool-rule flaw |
| `policies/broken.xml` | Deliberately invalid, to show validation |
| `src/Prefs.Core` | Evaluator: model, three-valued logic, XML loading, checks and canonical hashing, binding, dispatch |
| `src/Prefs.Sim` | Simulator: weather, APS tariff, generated households, device physics, strategies |
| `results/` | Output of the last full runs: one CSV row per home x weather year x strategy, plus the console output |

## Run

Requires the .NET 8 SDK. No third-party packages.

```
dotnet run -c Release --project src/Prefs.Sim -- validate
dotnet run -c Release --project src/Prefs.Sim -- simulate 40
dotnet run -c Release --project src/Prefs.Sim -- simulate-large 30
```

`simulate-large` uses large homes: a Sol-Ark 15K class inverter (12 kW from
battery), 30-45 kWh of storage, 15-19.5 kWp PV, two heat pumps, two EVs,
usually a pool and a sauna. Its static baseline adds peak shaving above 3 kW
once the battery is below half. Results go to `results-large.csv`.

`validate` checks every policy file and prints a SHA-256 of each valid
document's canonical form (comments and whitespace removed, attributes sorted).

`simulate N` runs N generated homes x 3 weather years x 6 strategies
(base, static, policy, policy with on-peak setback allowed, policy without its
grid cap, and the first draft) in 15-minute steps, prints segment summaries,
and writes `results.csv`.

The priority order in a preference document is the `priority` element: a list
of `entry`, `gridCap`, `batteryCharge` and `export` elements, highest first.
Solar still unused when the order reaches `export` is exported; later entries
get none of it.

Restore pulls only FSharp.Core 8.0.102 from nuget.org.

## Assumptions

- Tariff: APS Time-of-Use 4pm-7pm Weekdays with Demand Charge (R3-47), rates
  from aps.com/demandplan (Nov 2026). Calendar months stand in for billing
  months; holidays and the basic service charge are ignored.
- Export credit: a flat 7 cents/kWh (assumption).
- Weather, households and behavior are synthetic and seeded; every run is
  reproducible.
- Outage weights in the results are for scoring only; the policy has none.
