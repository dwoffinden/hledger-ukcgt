# `hledger-ukcgt`

https://gemini.google.com/app/7a93017196ebbbeb

TODO:

- disclaimers
- actual calculations:
  - S104
  - B&B
  - same-day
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
