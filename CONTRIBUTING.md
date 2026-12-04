# Contributing

1. Run `nix develop` to install the pre-commit hooks.

2. Make your contribution.

3. Run these successfully.

```
cabal test all
nix flake check
```

4. Make a PR to `development`.
5. Make sure CI passes
6. Ask for review
