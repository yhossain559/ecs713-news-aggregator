# Contributing

## Getting started

Install Stack, then run the test suite before making changes:

```sh
stack test
```

## Guidelines

- Keep application logic in `src/` and the executable entry point in `app/`.
- Add focused tests in `test/Spec.hs` for behavior changes.
- Keep sample fixtures and datasets deterministic.
- Run `stack test` before submitting a change.
