# Smart contracts for plant care accountability

## Summary

This pull request introduces three focused Clarity smart contracts that turn everyday plant care into transparent, on-chain signals. Each contract is self-contained, uses no traits or cross-contract calls, and models a different dimension of plant-parent behavior.

## Contracts

- **`soil-moisture-gaslighter`**
  - Registers plants with basic metadata.
  - Records soil moisture reports with a simple level scale.
  - Tracks watering events with a logical cooldown window.
  - Returns structured warnings when watering decisions conflict with recent moisture reports.

- **`photosynthesis-forecast`**
  - Maintains a plant registry with nickname and species.
  - Stores a light-exposure profile and last-rotation tick per plant.
  - Exposes a coarse forecast level (0 = fine, 1 = rotate soon, 2 = rotation overdue) based on how long it has been since rotation.

- **`overwater-early-warning`**
  - Keeps a minimal registry of plants to watch.
  - Aggregates watering events and last-watering time per plant.
  - Computes a simple risk score (0 = low, 1 = moderate, 2 = high) using a short logical time window and configurable thresholds.

## Design notes

- No traits, no cross-contract calls; each contract owns its own storage.
- Logical time counters are used instead of direct block-height access to keep the implementation portable and easy to reason about.
- State is modeled with core Clarity types only: `uint`, `bool`, `principal`, and bounded `string-utf8` values, plus `map` and `data-var` for persistence.

## Testing

- Ran `clarinet check` at the project root to validate all three contracts.
- Fixed all syntax and type errors until Clarinet reported `3 contracts checked` successfully (only warnings about unchecked parameters remain).

## Impact

- Establishes a clean project structure where `main` holds initialization files and documentation, while `development` carries the contract implementations.
- Provides a foundation for frontends or automation tools that want to nudge plant parents away from neglect and overwatering.