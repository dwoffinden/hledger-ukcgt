# `hledger-ukcgt`

https://gemini.google.com/app/7a93017196ebbbeb

Calculate Capital Gains Tax due from a hledger journal according to UK rules.

See https://gov.uk/capital-gains-tax.

This is for educational purposes only, get professional tax advice before filing your Self Assessment.

Initial version just outputs a CSV for use with https://cgtcalculator.com/example.htm

TODO:

- disclaimers
- https://cgtcalculator.com CSV output and tests
- actual calculations:
  - S104
  - B&B
  - same-day
  - allowances per tax year
- multi-commodity
- splits and spinoffs

## Build the project

```
nix develop --command cabal build
```

## Run the unit tests

```
nix develop --command cabal test hledger-ukcgt-test
```
## Run

```
nix develop --command cabal run hledger-ukcgt -- --file your.journal --commodity GOOG --account assets:broker
```
