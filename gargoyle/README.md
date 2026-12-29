# gargoyle
[![Haskell](https://img.shields.io/badge/language-Haskell-orange.svg)](https://haskell.org) [![Hackage](https://img.shields.io/hackage/v/gargoyle.svg)](https://hackage.haskell.org/package/gargoyle) [![Github CI](https://github.com/obsidiansystems/gargoyle/workflows/github-action/badge.svg)](https://github.com/obsidiansystems/gargoyle/actions) [![BSD3 License](https://img.shields.io/badge/license-BSD3-blue.svg)](https://github.com/obsidiansystems/gargoyle/blob/master/LICENSE)


Gargoyle is a framework for managing daemons from Haskell. Currently, the only requirement is that the daemon be able to communicate over a Unix domain socket. See [gargoyle-postgresql](https://hackage.haskell.org/package/gargoyle-postgresql) for an example that uses gargoyle to manage postgresql.

To use Gargoyle the client must:
* Define a value of the 'Gargoyle' type which specifies how to administer the daemon.
* Create an executable whose `main` is `gargoyleMain`. The name of this executable should match the executable name specified in the `_gargoyle_exec` field of the `Gargoyle`.
* The client will run their code with `withGargoyle` to gain access to the daemon.

# Importing into Haskell package set

```nix
haskellPackages.override {
  overrides = self: super:
    let gargoylePkgs = import ./path/to/gargoyle-repo { haskellPackages = self; };
    in gargoylePkgs // {
      # .. your overrides
    };
}
```

By default `gargoyle-postgresql-nix` will use the `postgresql` of the `pkgs` used by your `haskellPackages`. To override this, pass `postgresql` by changing the above line to look more like

```nix
gargoylePkgs = import ./path/to/gargoyle-repo { haskellPackages = self; postgresql = myCustomVersion; }
```

# Use with haskell.nix

## 1. Put `pg_ctl` on the build path

`gargoyle-postgresql-nix` records the path of `pg_ctl` when it compiles.
Add this module to your project:

```nix
({ pkgs, lib, ... }: {
  packages.gargoyle-postgresql-nix.components.library.pkgconfig =
    lib.mkForce [ [ pkgs.postgresql ] ];
})
```

## 2. Set the path of the monitor program

The library looks for `gargoyle-nix-postgres-monitor` in its own `bin`
directory. haskell.nix puts the monitor in a different store path. Thus the
program stops with this error:

```
.../bin/gargoyle-nix-postgres-monitor: createProcess: execvp: does not exist
```

Set `gargoyle_postgresql_nix_bindir` to the `bin` directory of the monitor:

```nix
let
  monitor = project.hsPkgs.gargoyle-postgresql-nix.components.exes.gargoyle-nix-postgres-monitor;
  exe = project.hsPkgs.my-app.components.exes.my-app;
in pkgs.runCommand "my-app" { nativeBuildInputs = [ pkgs.makeWrapper ]; } ''
  makeWrapper ${exe}/bin/my-app $out/bin/my-app \
    --set gargoyle_postgresql_nix_bindir ${monitor}/bin
''
```

Set the same variable for each test suite and development shell that starts a
local database.

# Hacking

Do something like this:

```shell
nix-shell -A gargoyle-postgresql.env --run 'cd gargoyle-postgresql && cabal new-repl'
```
