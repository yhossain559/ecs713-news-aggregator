# ECS713 News Aggregator

A small Haskell news-aggregation application for the ECS713U/P Functional
Programming module. It provides a starter domain model, in-memory database,
duplicate filtering, tag-based clustering, sample articles, and a console
renderer.

## Prerequisites

- [The Haskell Tool Stack](https://docs.haskellstack.org/)

## Build and run

```sh
stack test
stack run
```

The fixed clustering dataset is in `data/fixed-clustering-dataset.csv`. The
current sample application uses the in-code examples in `src/SampleData.hs`.
