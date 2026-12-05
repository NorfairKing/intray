# Intray

[![NixCI](https://staging.nix-ci.com/badge/gh:NorfairKing:intray)](https://staging.nix-ci.com/gh:NorfairKing:intray)


## Installation 

### Cloning

Clone the repository

``` shell
git clone https://github.com/NorfairKing/intray.git --recursive
```

### Building

#### With Nix

A flake is provided in `flake.nix`.


#### With cabal

``` shell
cabal install intray-cli
```

## Configuration

Running `intray --render-reference-documentation` shows the most up-to-date settings and how to configure them.

A home-manager module is provided in the `flake.nix`.
