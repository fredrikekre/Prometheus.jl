# Prometheus.jl changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [v1.8.0] - 2026-11-30
### Added
 - Document the custom collector interface with an executable temperature collector example.
   `Collector`, `metric_names`, `collect!`, `Metric`, and `Sample` are now marked `public`.
   The documentation explains that counters must reserve both `name` and `name_total`, and
   that `Prometheus.metric_names(Prometheus.Counter, name)` returns both. ([#41])
### Changed
 - OpenMetrics output omits histogram and summary `_sum` samples after a negative
   observation, and histogram `_sum` samples whenever bucket thresholds include negative
   values. These optional sums cannot have counter semantics under OpenMetrics 1.0.0.
   Negative observations remain accepted and Prometheus text output still includes sums.
   When a histogram sum is omitted, its `_count` sample is also omitted as required by
   OpenMetrics; the count remains available in the `+Inf` bucket. ([#41])
 - `inc(::Counter, NaN)` and `observe(::Union{Histogram, Summary}, v)` with `NaN` or infinite
   `v` now throw a `Prometheus.ArgumentError` before changing any values, counts, or
   buckets, so histogram and summary sums can never become `NaN`. Gauges continue to accept
   `NaN`. ([#41])
 - Registering collectors whose names collide after OpenMetrics `_total` normalization now
   throws an `ArgumentError`, even though such combinations produce valid Prometheus text
   format output. For example, `Counter("foo")` together with `Gauge("foo_total")`, or a
   user metric named `julia_gc_alloc` alongside the built-in `GCCollector`, was previously
   accepted. Rename one of the colliding metrics if this affects you. ([#41])
### Fixed
 - Read process clock-tick and page-size parameters from Julia instead of invoking
   `getconf`, so process metrics also work when the command is absent from `PATH`. ([#41])
 - Serialize first-use `ProcessCollector` initialization so concurrent scrapes share a
   fully initialized set of process parameters. ([#41])
 - Require strictly increasing histogram bucket boundaries and reject `NaN`, preventing
   duplicate bucket samples (including equivalent `-0.0` and `0.0` boundaries). Invalid
   buckets for histogram families are now reported when the family is constructed instead
   of on the first call to `labels`. ([#41])
 - Reject duplicate family label names and the reserved `le` label on histogram families
   during construction, before they can produce invalid samples. ([#41])
 - Reject counter name collisions introduced by OpenMetrics `_total` normalization,
   including counters in families and the built-in GC and process collectors. ([#41])
 - Reserve generated `_count`, `_sum`, and `_bucket` metric names when registering
   histogram and summary families, and reserve `_bucket` for standalone histograms. ([#41])
 - Collect a consistent histogram snapshot while observations are recorded concurrently,
   keeping bucket counts cumulative and the `+Inf` bucket equal to `_count`. ([#42])

## [v1.7.0] - 2026-11-28
### Added
 - New method `expose(::HTTP.Request, reg = DEFAULT_REGISTRY; compress = true)` that returns
   an `HTTP.Response`, for use in request handler functions (e.g. with `HTTP.serve` or an
   `HTTP.Router`). It supports the same content negotiation (`Accept`), gzip compression
   (`Accept-Encoding`), and `HEAD` handling as `expose(::HTTP.Stream)`. ([#39])
### Changed
 - `expose(::HTTP.Stream)` now gzip-compresses directly into the HTTP stream instead of
   piping through an intermediate buffer stream and a background task. This removes the
   dependency on SimpleBufferStream.jl and adds a direct dependency on
   TranscodingStreams.jl (already an indirect dependency through CodecZlib.jl). ([#38])

## [v1.6.0] - 2026-07-09
### Added
 - OpenMetrics 1.0.0 text output (`application/openmetrics-text; version=1.0.0; charset=utf-8`).
   `expose(::HTTP.Stream)` now parses the client's `Accept` header, picks the highest-q
   supported format, and emits either Prometheus text 0.0.4 (default) or OpenMetrics 1.0.0.
   OpenMetrics differences from Prom text: counter sample lines carry a `_total` suffix
   (HELP/TYPE keep the base name) and the exposition ends with a `# EOF` trailer.
   Prometheus 3-style scrapers, which prefer OpenMetrics at `q=0.75`, now automatically
   receive the OpenMetrics form. ([#36])
### Changed
 - `expose(::HTTP.Stream)` now honors the request's `Accept` header. If the client sent an
   `Accept` header that doesn't include `text/plain; version=0.0.4` (or a compatible
   superset such as `text/plain`, `text/*`, or `*/*`) with non-zero q-value, the response
   is now `406 Not Acceptable`. Requests without an `Accept` header, or with `*/*`, are
   unaffected — so curl, browsers, and standard Prometheus scrapers all continue to work.
   ([#35])
 - `expose(::HTTP.Stream)` responses now include `Vary: Accept, Accept-Encoding`, signalling
   to shared caches (proxies, CDNs) that the response depends on both request headers.
   ([#35])
### Fixed
 - Histogram exposition now emits `le="+Inf"` (previously `le="Inf"`) for the `Inf` bucket.
   `+Inf` is required by OpenMetrics and is what every other reference client emits; Prom
   text accepts both. ([#36])
### Removed
 - Dropped support for Julia versions below 1.10. Julia 1.10 (the current LTS) is now the
   minimum supported version for this and future releases. ([#22])

## [v1.5.1] - 2026-07-03
### Fixed
 - `Summary` collectors now reserve the base metric name in addition to `_count`/`_sum`, so
   a `Summary` and a `Counter`/`Gauge` sharing a name are correctly rejected at
   registration. ([#34])
 - Removed the 1 MB cap on `expose_io`'s scratch buffer that could silently truncate output
   for large metrics (e.g. histogram families with high label cardinality). ([#34])
 - Preserve numeric bucket order for `Family{Histogram}` exposition. Buckets are now emitted
   with `le` in ascending numeric order (previously they were sorted lexicographically, e.g.
   `"10.0"` before `"2.5"` with the default bucket set), as required by the Prometheus text
   format and OpenMetrics specs. ([#34])
 - `expose(::HTTP.Stream)` now cleans up the compressor task when the HTTP write fails (e.g.
   client disconnect mid-stream), avoiding a background task that would otherwise buffer the
   rest of the payload in memory. ([#34])
 - Guarded the `Int(val)` conversion in exposition against overflow, so integer-valued
   `Float64` values beyond `typemax(Int64)` no longer throw `InexactError` at exposition
   time. ([#34])

## [v1.5.0] - 2026-07-02
### Added
 - Support for HTTP.jl version 2. ([#30], [#31])
### Fixed
 - Fixed `Content-Encoding` to match the spec (q-values and wildcards). ([#30], [#31])

## [v1.4.1] - 2024-10-23
### Fixed
 - Metric names for histogram buckets now correctly appends the `_bucket` suffix. ([#21])

## [v1.4.0] - 2024-07-12
### Changed
 - The public API of Prometheus.jl is now marked `public` in Julia versions that support it.
   The public names are: `CollectorRegistry`, `register`, `unregister`, `Counter`, `Gauge`,
   `Histogram`, `Summary`, `GCCollector`, `ProcessCollector`, `inc`, `dec`, `set`,
   `set_to_current_time`, `observe`, `@inprogress`, `@time`, `Family`, `labels`, `remove`,
   `clear`, and `expose`. ([#19])

## [v1.3.0] - 2023-11-29
### Added
 - `Base.getindex` is overloaded for the `Prometheus.Family` collector to have the same
   meaning as `Prometheus.labels`. `family[labels]` is equivalent to
   `Prometheus.labels(family, labels)`. ([#13])
### Fixed
 - The `ProcessCollector` is now initialized on first use in a given process. This fixes a
   bug where values cached during precompilation (e.g. system boot time) would be used
   instead of the current values. ([#14])

## [v1.2.0] - 2023-11-22
### Added
 - The fourth basic collector, `Histogram`, have been added. ([#10])

## [v1.1.0] - 2023-11-13
### Added
 - New macro `Prometheus.@time collector <expr>` for timing `<expr>` and pass the elapsed
   time to the collector. `<expr>` can be a single expression, a block, or a function
   *definition*. In the latter case, all calls to the function will be instrumented (no
   matter the call site). See documentation for more details. ([#6])
 - New macro `Prometheus.@inprogress collector <expr>` to track number of in-progress
   concurrent evalutations of `<expr>`. Just like `Prometheus.@time`, valid `<expr>`s are
   single expressions, blocks, and function definitions. See documentation for more details.
   ([#6])
 - New ways to specify label names and label values in `Prometheus.Family{C}`. Label names
   can now be passed to the constructor as i) a tuple of strings or symbols, ii) a named
   tuple type (names used for label names), or iii) a custom struct type (field names used
   for label names). Similarly, label values (passed to e.g. `Prometheus.labels`) can be
   passed as i) tuple of strings, ii) named tuple, iii) struct instance. See documentation
   for examples and more details. ([#7])

## [v1.0.1] - 2023-11-06
### Fixed
 - Fixed verification of metric names and label names.
 - Correctly escape special characters in exposition (specifically help and label values).

## [v1.0.0] - 2023-11-05

First stable release of Prometheus.jl:

 - Supported basic collectors: Counter, Gauge, Summary
 - GCCollector for metrics about allocations and garbage collection
 - ProcessCollector for process metrics such as CPU time and I/O operations (requires the
   /proc file system).
 - Support for default and custom collector registries
 - Support for metric labeling
 - Support for exposing metrics to file and over HTTP
 - Support for gzip compression when exposing over HTTP

See [README.md](README.md) for details and documentation.


<!-- Links generated by Changelog.jl -->

[v1.0.0]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.0.0
[v1.0.1]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.0.1
[v1.1.0]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.1.0
[v1.2.0]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.2.0
[v1.3.0]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.3.0
[v1.4.0]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.4.0
[v1.4.1]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.4.1
[v1.5.0]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.5.0
[v1.5.1]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.5.1
[v1.6.0]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.6.0
[v1.7.0]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.7.0
[v1.8.0]: https://github.com/fredrikekre/Prometheus.jl/releases/tag/v1.8.0
[#6]: https://github.com/fredrikekre/Prometheus.jl/issues/6
[#7]: https://github.com/fredrikekre/Prometheus.jl/issues/7
[#10]: https://github.com/fredrikekre/Prometheus.jl/issues/10
[#13]: https://github.com/fredrikekre/Prometheus.jl/issues/13
[#14]: https://github.com/fredrikekre/Prometheus.jl/issues/14
[#19]: https://github.com/fredrikekre/Prometheus.jl/issues/19
[#21]: https://github.com/fredrikekre/Prometheus.jl/issues/21
[#22]: https://github.com/fredrikekre/Prometheus.jl/issues/22
[#30]: https://github.com/fredrikekre/Prometheus.jl/issues/30
[#31]: https://github.com/fredrikekre/Prometheus.jl/issues/31
[#34]: https://github.com/fredrikekre/Prometheus.jl/issues/34
[#35]: https://github.com/fredrikekre/Prometheus.jl/issues/35
[#36]: https://github.com/fredrikekre/Prometheus.jl/issues/36
[#38]: https://github.com/fredrikekre/Prometheus.jl/issues/38
[#39]: https://github.com/fredrikekre/Prometheus.jl/issues/39
[#41]: https://github.com/fredrikekre/Prometheus.jl/issues/41
[#42]: https://github.com/fredrikekre/Prometheus.jl/issues/42
