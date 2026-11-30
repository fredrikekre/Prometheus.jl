# SPDX-License-Identifier: MIT

module Prometheus

using CodecZlib: GzipCompressor, GzipCompressorStream
using HTTP: HTTP

if VERSION >= v"1.11.0-DEV.469"
    let str = """
        public CollectorRegistry, register, unregister,
            Counter, Gauge, Histogram, Summary, GCCollector, ProcessCollector,
            inc, dec, set, set_to_current_time, observe, @inprogress, @time,
            Family, labels, remove, clear,
            expose,
            Collector, metric_names, collect!, Metric, Sample
        """
        eval(Meta.parse(str))
    end
end

# TODO: Simplify the interface for subtyping Collector. Implementing collect! currently
# requires building Metric and Sample objects by hand, e.g.
# `Sample(nothing, nothing, nothing, value)`. Options:
#  - Document a pattern where a custom collector holds built-in collectors (a Gauge or
#    Family{Gauge} with `registry = nothing`), updates them in collect!, and delegates
#    collect! and metric_names to them. Metric and Sample could then become internal again.
#  - Add a built-in callback-based counter (cf. CounterFunc in client_golang) for mirroring
#    external cumulative values, which the delegation pattern cannot express since a
#    Counter cannot be set.
#  - Alternatively, add convenience constructors such as `Sample(value; suffix, labels)`
#    and `Metric(type, name, help, value::Real)`, and validate the metric type string.
abstract type Collector end

metric_names(::Type{<:Collector}, name::String) = (name,)

#########
# Utils #
#########

abstract type PrometheusException <: Exception end

struct ArgumentError <: PrometheusException
    msg::String
end
function Base.showerror(io::IO, err::ArgumentError)
    print(io, "Prometheus.", nameof(typeof(err)), ": ", err.msg)
    return
end

struct AssertionError <: PrometheusException
    msg::String
end
macro assert(cond)
    msg = string(cond)
    return :($(esc(cond)) || throw(AssertionError($msg)))
end

function Base.showerror(io::IO, err::AssertionError)
    print(
        io,
        "Prometheus.AssertionError: `", err.msg, "`. This is unexpected, please file an " *
            "issue at https://github.com/fredrikekre/Prometheus.jl/issues/new.",
    )
    return
end

# https://prometheus.io/docs/concepts/data_model/#metric-names-and-labels
# Metric names may contain ASCII letters, digits, underscores, and colons.
# It must match the regex [a-zA-Z_:][a-zA-Z0-9_:]*.
# Note: The colons are reserved for user defined recording rules. They should
# not be used by exporters or direct instrumentation.
function verify_metric_name(metric_name::String)
    metric_name_regex = r"^[a-zA-Z_:][a-zA-Z0-9_:]*$"
    if !occursin(metric_name_regex, metric_name)
        throw(ArgumentError("metric name \"$(metric_name)\" is invalid"))
    end
    return metric_name
end

#####################
# CollectorRegistry #
#####################

struct CollectorRegistry
    lock::ReentrantLock
    collectors::Base.IdSet{Collector}
    function CollectorRegistry()
        return new(ReentrantLock(), Base.IdSet{Collector}())
    end
end

function register(reg::CollectorRegistry, collector::Collector)
    existing_names = Set{String}() # TODO: Cache existing_names in the registry?
    @lock reg.lock begin
        for c in reg.collectors
            union!(existing_names, metric_names(c))
        end
        for metric_name in metric_names(collector)
            if metric_name in existing_names
                throw(ArgumentError("collector already contains a metric with the name \"$(metric_name)\""))
            end
        end
        push!(reg.collectors, collector)
    end
    return
end

function unregister(reg::CollectorRegistry, collector::Collector)
    @lock reg.lock delete!(reg.collectors, collector)
    return
end

##############
# Collectors #
##############

# abstract type Collector end

function collect(collector::Collector)
    return collect!(Metric[], collector)
end

########################
# Counter <: Collector #
########################
# https://prometheus.io/docs/instrumenting/writing_clientlibs/#counter

# TODO: A counter is ENCOURAGED to have:
#  - A way to count exceptions throw/raised in a given piece of code, and optionally only
#    certain types of exceptions. This is count_exceptions in Python.

mutable struct Counter <: Collector
    const metric_name::String
    const help::String
    @atomic value::Float64

    function Counter(
            metric_name::String, help::String;
            registry::Union{CollectorRegistry, Nothing} = DEFAULT_REGISTRY,
        )
        initial_value = 0.0
        counter = new(verify_counter_name(metric_name), help, initial_value)
        if registry !== nothing
            register(registry, counter)
        end
        return counter
    end
end

"""
    Prometheus.Counter(name, help; registry=DEFAULT_REGISTRY)

Construct a Counter collector.

**Arguments**
 - `name :: String`: the name of the counter metric.
 - `help :: String`: the documentation for the counter metric.

**Keyword arguments**
 - `registry :: Prometheus.CollectorRegistry`: the registry in which to register the
   collector. If not specified the default registry is used. Pass `registry = nothing` to
   skip registration.

**Methods**
 - [`Prometheus.inc`](@ref): increment the counter.
"""
Counter(::String, ::String; kwargs...)

function metric_names(counter::Counter)
    return metric_names(Counter, counter.metric_name)
end

# A counter name must keep a non-empty base name after OpenMetrics strips the `_total`
# suffix, so `_total` on its own is rejected.
function verify_counter_name(name::String)
    verify_metric_name(name)
    if name == "_total"
        throw(ArgumentError("metric name \"_total\" is invalid for a counter: the name must not be empty without the \"_total\" suffix"))
    end
    return name
end

function counter_names(name::String)
    base = endswith(name, "_total") ? String(chop(name; tail = length("_total"))) : name
    return base, base * "_total"
end

function metric_names(::Type{Counter}, name::String)
    # Reserve both OpenMetrics metadata and sample names, including the name
    # used by Prometheus text exposition.
    return counter_names(name)
end

"""
    Prometheus.inc(counter::Counter, v::Real = 1)

Increment the value of the counter with `v`. The value defaults to `v = 1`.

Throw a `Prometheus.ArgumentError` if `v < 0` (a counter must not decrease) or `v` is
`NaN`. The counter is left unchanged when the value is rejected.
"""
function inc(counter::Counter, v::Real = 1.0)
    v < 0 && throw(ArgumentError("invalid value $v: a counter must not decrease"))
    v = convert(Float64, v)
    isnan(v) && throw(ArgumentError("invalid value NaN for counter increment"))
    @atomic counter.value += v
    return nothing
end

function collect!(metrics::Vector, counter::Counter)
    metric = Metric(
        "counter", counter.metric_name, counter.help,
        Sample(nothing, nothing, nothing, @atomic(counter.value))
    )
    push!(metrics, metric)
    return metrics
end


######################
# Gauge <: Collector #
######################
# https://prometheus.io/docs/instrumenting/writing_clientlibs/#gauge

mutable struct Gauge <: Collector
    const metric_name::String
    const help::String
    @atomic value::Float64

    function Gauge(
            metric_name::String, help::String;
            registry::Union{CollectorRegistry, Nothing} = DEFAULT_REGISTRY,
        )
        initial_value = 0.0
        gauge = new(verify_metric_name(metric_name), help, initial_value)
        if registry !== nothing
            register(registry, gauge)
        end
        return gauge
    end
end

"""
    Prometheus.Gauge(name, help; registry=DEFAULT_REGISTRY)

Construct a Gauge collector.

**Arguments**
 - `name :: String`: the name of the gauge metric.
 - `help :: String`: the documentation for the gauge metric.

**Keyword arguments**
 - `registry :: Prometheus.CollectorRegistry`: the registry in which to register the
   collector. If not specified the default registry is used. Pass `registry = nothing` to
   skip registration.

**Methods**
 - [`Prometheus.inc`](@ref inc(::Gauge, ::Real)): increment the value
   of the gauge.
 - [`Prometheus.dec`](@ref): decrement the value of the gauge.
 - [`Prometheus.set`](@ref): set the value of the gauge.
 - [`Prometheus.set_to_current_time`](@ref): set the value of the gauge to the
   current unixtime.
 - [`Prometheus.@time`](@ref): time a section and set the value of the the gauge to the
   elapsed time.
 - [`Prometheus.@inprogress`](@ref): Track number of inprogress operations; increment the
   gauge when entering the section, decrement it when leaving.
"""
Gauge(::String, ::String; kwargs...)

function metric_names(gauge::Gauge)
    return (gauge.metric_name,)
end

"""
    Prometheus.inc(gauge::Gauge, v::Real = 1)

Increment the value of the gauge with `v`.
`v` defaults to `v = 1`.
"""
function inc(gauge::Gauge, v::Real = 1.0)
    @atomic gauge.value += convert(Float64, v)
    return nothing
end

"""
    Prometheus.dec(gauge::Gauge, v::Real = 1)

Decrement the value of the gauge with `v`.
`v` defaults to `v = 1`.
"""
function dec(gauge::Gauge, v::Real = 1.0)
    @atomic gauge.value -= convert(Float64, v)
    return nothing
end

"""
    Prometheus.set(gauge::Gauge, v::Real)

Set the value of the gauge to `v`.
"""
function set(gauge::Gauge, v::Real)
    @atomic gauge.value = convert(Float64, v)
    return nothing
end

"""
    Prometheus.set_to_current_time(gauge::Gauge)

Set the value of the gauge to the current unixtime in seconds.
"""
function set_to_current_time(gauge::Gauge)
    @atomic gauge.value = time()
    return nothing
end

function collect!(metrics::Vector, gauge::Gauge)
    metric = Metric(
        "gauge", gauge.metric_name, gauge.help,
        Sample(nothing, nothing, nothing, @atomic(gauge.value)),
    )
    push!(metrics, metric)
    return metrics
end


##########################
# Histogram <: Collector #
##########################
# https://prometheus.io/docs/instrumenting/writing_clientlibs/#histogram

# A histogram SHOULD have the same default buckets as other client libraries.
# https://github.com/prometheus/client_python/blob/d8306b7b39ed814f3ec667a7901df249cee8a956/prometheus_client/metrics.py#L565
const DEFAULT_BUCKETS = [
    0.005, 0.01, 0.025, 0.05, 0.075, 0.1, 0.25, 0.5, 0.75, 1.0, 2.5, 5.0, 7.5, 10.0, Inf,
]

mutable struct Histogram <: Collector
    const metric_name::String
    const help::String
    const buckets::Vector{Float64}
    @atomic _count::Int
    @atomic _sum::Float64
    @atomic _negative_observations::Int
    const bucket_counters::Vector{Threads.Atomic{Int}}

    function Histogram(
            metric_name::String, help::String; buckets::Vector{Float64} = DEFAULT_BUCKETS,
            registry::Union{CollectorRegistry, Nothing} = DEFAULT_REGISTRY,
        )
        # Make a copy of and verify buckets
        buckets = copy(buckets)
        if any(isnan, buckets) || !all(i -> buckets[i - 1] < buckets[i], 2:length(buckets))
            throw(ArgumentError("buckets must be strictly increasing and not NaN"))
        end
        length(buckets) > 0 && buckets[end] != Inf && push!(buckets, Inf)
        length(buckets) < 2 && throw(ArgumentError("must have at least two buckets"))
        initial_sum = 0.0
        initial_count = 0
        bucket_counters = [Threads.Atomic{Int}(0) for _ in 1:length(buckets)]
        histogram = new(
            verify_metric_name(metric_name), help, buckets,
            initial_count, initial_sum, 0, bucket_counters,
        )
        if registry !== nothing
            register(registry, histogram)
        end
        return histogram
    end
end

"""
    Prometheus.Histogram(name, help; buckets=DEFAULT_BUCKETS, registry=DEFAULT_REGISTRY)

Construct a Histogram collector.

**Arguments**
 - `name :: String`: the name of the histogram metric.
 - `help :: String`: the documentation for the histogram metric.

**Keyword arguments**
 - `buckets :: Vector{Float64}`: the upper bounds for the histogram buckets. The buckets
   must be strictly increasing and must not contain `NaN`. `Inf` will be added as a last
   bucket if not already included. The default
   buckets are `DEFAULT_BUCKETS = $(DEFAULT_BUCKETS)`.
 - `registry :: Prometheus.CollectorRegistry`: the registry in which to register the
   collector. If not specified the default registry is used. Pass `registry = nothing` to
   skip registration.

**Methods**
 - [`Prometheus.observe`](@ref): add an observation to the histogram.
 - [`Prometheus.@time`](@ref): time a section and add the elapsed time as an observation.
"""
Histogram(::String, ::String; kwargs...)

function metric_names(histogram::Histogram)
    return metric_names(Histogram, histogram.metric_name)
end

function metric_names(::Type{Histogram}, name::String)
    return (
        name * "_count", name * "_sum", name * "_bucket", name,
    )
end

"""
    Prometheus.observe(histogram::Histogram, v::Real)

Add the observed value `v` to the histogram.
This increases the sum and count of the histogram with `v` and `1`, respectively, and
increments the counter for all buckets containing `v`.

Negative observations are accepted. Prometheus text output includes their sum, but
OpenMetrics output omits the sum after the first negative observation, or whenever
the histogram has negative bucket thresholds. OpenMetrics requires sums to behave
as counters. When the sum is omitted, OpenMetrics also omits `_count`; the count
remains available from the `+Inf` bucket. Prometheus text still exposes `_count`.

Throw a `Prometheus.ArgumentError`, leaving the histogram unchanged, if `v` is `NaN` or if
adding `v` would make the sum `NaN` (observing `-Inf` after `Inf`, or vice versa).
"""
function observe(histogram::Histogram, v::Real)
    v = convert(Float64, v)
    isnan(v) && throw(ArgumentError("invalid value NaN for observation"))
    add_to_sum!(histogram, v)
    @atomic histogram._count += 1
    for (bucket, bucket_counter) in zip(histogram.buckets, histogram.bucket_counters)
        # TODO: Iterate in reverse and break early
        if v <= bucket
            Threads.atomic_add!(bucket_counter, 1)
        end
    end
    return nothing
end

function collect!(metrics::Vector, histogram::Histogram)
    label_names = LabelNames(("le",))
    samples = Vector{Sample}(undef, 2 + length(histogram.buckets))
    count = @atomic histogram._count
    # Read the sum before checking negative observations: an update that could
    # decrease this snapshot must already have published its negative observation.
    sum = @atomic histogram._sum
    openmetrics_sum = histogram.buckets[1] >= 0 && (@atomic histogram._negative_observations) == 0
    # OpenMetrics permits a histogram _count sample if and only if _sum is present.
    samples[1] = Sample("_count", nothing, nothing, count; openmetrics = openmetrics_sum)
    samples[2] = Sample("_sum", nothing, nothing, sum; openmetrics = openmetrics_sum)
    for i in 1:length(histogram.buckets)
        sample = Sample(
            "_bucket", label_names,
            LabelValues((format_bucket_boundary(histogram.buckets[i]),)),
            histogram.bucket_counters[i][],
        )
        samples[2 + i] = sample
    end
    metric = Metric("histogram", histogram.metric_name, histogram.help, samples)
    push!(metrics, metric)
    return metrics
end


########################
# Summary <: Collector #
########################
# https://prometheus.io/docs/instrumenting/writing_clientlibs/#summary

mutable struct Summary <: Collector
    const metric_name::String
    const help::String
    @atomic _count::Int
    @atomic _sum::Float64
    @atomic _negative_observations::Int

    function Summary(
            metric_name::String, help::String;
            registry::Union{CollectorRegistry, Nothing} = DEFAULT_REGISTRY,
        )
        initial_count = 0
        initial_sum = 0.0
        summary = new(verify_metric_name(metric_name), help, initial_count, initial_sum, 0)
        if registry !== nothing
            register(registry, summary)
        end
        return summary
    end
end

"""
    Prometheus.Summary(name, help; registry=DEFAULT_REGISTRY)

Construct a Summary collector.

**Arguments**
 - `name :: String`: the name of the summary metric.
 - `help :: String`: the documentation for the summary metric.

**Keyword arguments**
 - `registry :: Prometheus.CollectorRegistry`: the registry in which to register the
   collector. If not specified the default registry is used. Pass `registry = nothing` to
   skip registration.

**Methods**
 - [`Prometheus.observe`](@ref observe(::Summary, ::Real)): add an observation to the
   summary.
 - [`Prometheus.@time`](@ref): time a section and add the elapsed time as an observation.
"""
Summary(::String, ::String; kwargs...)

function metric_names(summary::Summary)
    return metric_names(Summary, summary.metric_name)
end

metric_names(::Type{Summary}, name::String) = (name * "_count", name * "_sum", name)

"""
    Prometheus.observe(summary::Summary, v::Real)

Add the observed value `v` to the summary.
This increases the sum and count of the summary with `v` and `1`, respectively.

Negative observations are accepted. Prometheus text output includes their sum, but
OpenMetrics output omits the sum after the first negative observation because it can
no longer behave as a counter. The count is still exposed.

Throw a `Prometheus.ArgumentError`, leaving the summary unchanged, if `v` is `NaN` or if
adding `v` would make the sum `NaN` (observing `-Inf` after `Inf`, or vice versa).
"""
function observe(summary::Summary, v::Real)
    v = convert(Float64, v)
    isnan(v) && throw(ArgumentError("invalid value NaN for observation"))
    add_to_sum!(summary, v)
    @atomic summary._count += 1
    return nothing
end

# Add `v` to the `_sum` field with a compare-and-swap loop so that an observation that would
# turn the sum into `NaN` (`Inf + -Inf`) can be rejected without changing the sum, count,
# or buckets.
function add_to_sum!(collector::Union{Histogram, Summary}, v::Float64)
    # Publish negative observations before modifying the sum, so concurrent scrapes
    # cannot expose a decreasing sum as an OpenMetrics counter. Count both accepted
    # and pending observations, rolling back the pending count if an update is rejected.
    # The NaN check below is the only way out of the loop other than success, so the
    # rollback happens right before the throw.
    negative = v < 0
    negative && (@atomic collector._negative_observations += 1)
    old = @atomic collector._sum
    while true
        new = old + v
        if isnan(new)
            negative && (@atomic collector._negative_observations -= 1)
            throw(ArgumentError("invalid value $v for observation: the sum would become NaN"))
        end
        old, success = @atomicreplace collector._sum old => new
        success && return nothing
    end
    return
end

function collect!(metrics::Vector, summary::Summary)
    sum = @atomic summary._sum
    openmetrics_sum = (@atomic summary._negative_observations) == 0
    metric = Metric(
        "summary", summary.metric_name, summary.help,
        [
            Sample("_count", nothing, nothing, @atomic(summary._count)),
            Sample("_sum", nothing, nothing, sum; openmetrics = openmetrics_sum),
        ]
    )
    push!(metrics, metric)
    return metrics
end


################
# "Decorators" #
################

"""
    Prometheus.@time collector expr

Time the evaluation of `expr` and send the elapsed time in seconds to `collector`. The
specific action depends on the type of collector:

 - `collector :: Gauge`: set the value of the gauge to the elapsed time
   ([`Prometheus.set`](@ref))
 - `collector :: Histogram` and `collector :: Summary`: add the elapsed time as an
   observation ([`Prometheus.observe`](@ref))

The expression to time, `expr`, can be a single expression (for example a function call), or
a code block (`begin`, `let`, etc), e.g.
```julia
Prometheus.@time collector <expr>

Prometheus.@time collector begin
    <expr>
end
```

It is also possible to apply the macro to a function *definition*, i.e.
```julia
Prometheus.@time collector function time_this(args...)
    # function body
end
```
to time every call to this function (covering all call sites).
"""
macro time(collector, expr)
    return expr_gen(:time, collector, expr)
end

at_time(gauge::Gauge, v) = set(gauge, v)
at_time(summary::Summary, v) = observe(summary, v)
at_time(histogram::Histogram, v) = observe(histogram, v)

"""
    Prometheus.@inprogress collector expr

Track the number of concurrent in-progress evaluations of `expr`. From the builtin
collectors this is only applicable to the [`Gauge`](@ref) -- the value of the gauge is
incremented with 1 when entering the section, and decremented with 1 when exiting the
section.

The expression, `expr`, can be a single expression (for example a function call), or a code
block (`begin`, `let`, etc), e.g.
```julia
Prometheus.@inprogress collector <expr>

Prometheus.@inprogress collector begin
    <expr>
end
```

It is also possible to apply the macro to a function *definition*, i.e.
```julia
Prometheus.@inprogress collector function track_this(args...)
    # function body
end
```
to track number of concurrent in-progress calls (covering all call sites).
"""
macro inprogress(collector, expr)
    return expr_gen(:inprogress, collector, expr)
end

at_inprogress_enter(gauge::Gauge) = inc(gauge)
at_inprogress_exit(gauge::Gauge) = dec(gauge)

function expr_gen(macroname, collector, code)
    if macroname === :time
        local cllctr, t0, val
        @gensym cllctr t0 val
        preamble = Expr[
            Expr(:(=), cllctr, esc(collector)),
            Expr(:(=), t0, Expr(:call, time)),
        ]
        postamble = Expr[
            Expr(:(=), val, Expr(:call, max, Expr(:call, -, Expr(:call, time), t0), 0.0)),
            Expr(:call, at_time, cllctr, val),
        ]
    elseif macroname === :inprogress
        local cllctr
        @gensym cllctr
        preamble = Expr[
            Expr(:(=), cllctr, esc(collector)),
            Expr(:call, at_inprogress_enter, cllctr),
        ]
        postamble = Expr[
            Expr(:call, at_inprogress_exit, cllctr),
        ]
    else
        throw(ArgumentError("unknown macro name $(repr(macroname))"))
    end
    local ret
    @gensym ret
    if Meta.isexpr(code, :function) || Base.is_short_function_def(code)
        @assert length(code.args) == 2
        fsig = esc(code.args[1])
        fbody = esc(code.args[2])
        return Expr(
            code.head, # might as well preserve :function or :(=)
            fsig,
            Expr(
                :block,
                preamble...,
                Expr(
                    :tryfinally,
                    Expr(:(=), ret, fbody),
                    Expr(:block, postamble...),
                ),
                ret,
            ),
        )
    else
        return Expr(
            :block,
            preamble...,
            Expr(
                :tryfinally,
                Expr(:(=), ret, esc(code)),
                Expr(:block, postamble...),
            ),
            ret,
        )
    end
end


####################################
# Family{<:Collector} <: Collector #
####################################

# https://prometheus.io/docs/concepts/data_model/#metric-names-and-labels
# - Labels may contain ASCII letters, numbers, as well as underscores.
#   They must match the regex [a-zA-Z_][a-zA-Z0-9_]*.
# - Label names beginning with __ (two "_") are reserved for internal use.
function verify_label_name(label_name::String)
    label_name_regex = r"^[a-zA-Z_][a-zA-Z0-9_]*$"
    if !occursin(label_name_regex, label_name) || startswith(label_name, "__")
        throw(ArgumentError("label name \"$(label_name)\" is invalid"))
    end
    return label_name
end

struct LabelNames{N}
    label_names::NTuple{N, Symbol}
    function LabelNames(label_names::NTuple{N, Symbol}) where {N}
        for label_name in label_names
            verify_label_name(String(label_name))
        end
        allunique(label_names) || throw(ArgumentError("label names must be unique"))
        return new{N}(label_names)
    end
end

# Tuple of strings
function LabelNames(label_names::NTuple{N, String}) where {N}
    return LabelNames(map(Symbol, label_names))
end

# NamedTuple-type or a (user defined) struct
function LabelNames(::Type{T}) where {T}
    return LabelNames(fieldnames(T))
end

struct LabelValues{N}
    label_values::NTuple{N, String}
end

function make_label_values(::LabelNames{N}, label_values::NTuple{N, String}) where {N}
    return LabelValues(label_values)
end

stringify(str::String) = str
stringify(str) = String(string(str))::String

# Heterogeneous tuple
function make_label_values(::LabelNames{N}, label_values::Tuple{Vararg{Any, N}}) where {N}
    return LabelValues(map(stringify, label_values)::NTuple{N, String})
end

# NamedTuple or a (user defined) struct
function make_label_values(label_names::LabelNames{N}, label_values) where {N}
    t::NTuple{N, String} = ntuple(N) do i
        stringify(getfield(label_values, label_names.label_names[i]))::String
    end
    return LabelValues{N}(t)
end

function Base.hash(l::LabelValues, h::UInt)
    h = hash(0x94a2d04ee9e5a55b, h) # hash("Prometheus.LabelValues") on Julia 1.9.3
    for v in l.label_values
        h = hash(v, h)
    end
    return h
end

function Base.:(==)(l1::LabelValues, l2::LabelValues)
    return l1.label_values == l2.label_values
end

struct Family{C, N, F} <: Collector
    metric_name::String
    help::String
    label_names::LabelNames{N}
    children::Dict{LabelValues{N}, C}
    lock::ReentrantLock
    constructor::F

    function Family{C}(
            metric_name::String, help::String, args_first, args_tail...;
            registry::Union{CollectorRegistry, Nothing} = DEFAULT_REGISTRY, kwargs...,
        ) where {C}
        # Support ... on non-final argument
        args_all = (args_first, args_tail...)
        label_names = last(args_all)
        args = Base.front(args_all)
        @assert(isempty(args))
        # TODO: Perhaps extract this into
        # make_constructor(::Type{Collector}, metric_name, help, args...; kwargs...)
        # so that some Collectors (like Counter) can skip the closure over args and kwargs.
        function constructor()
            return C(metric_name, help, args...; kwargs..., registry = nothing)::C
        end
        labels = LabelNames(label_names)
        if C === Histogram && :le in labels.label_names
            throw(ArgumentError("label name \"le\" is reserved for histogram buckets"))
        end
        # Construct (and discard) one child so that invalid arguments (e.g. histogram
        # buckets) are reported here instead of on the first call to `labels`.
        constructor()
        N = length(labels.label_names)
        children = Dict{LabelValues{N}, C}()
        lock = ReentrantLock()
        family = new{C, N, typeof(constructor)}(
            verify_metric_name(metric_name), help, labels, children, lock, constructor,
        )
        if registry !== nothing
            register(registry, family)
        end
        return family
    end
end

"""
    Prometheus.Family{C}(name, help, args..., label_names; registry=DEFAULT_REGISTRY, kwargs...)

Create a labeled collector family with labels given by `label_names`. For every new set of
label values encountered a new collector of type `C <: Collector` will be created, see
[`Prometheus.labels`](@ref).

**Arguments**
 - `name :: String`: the name of the family metric.
 - `help :: String`: the documentation for the family metric.
 - `args...`: any extra positional arguments required for `C`s constructor, see
   [`Prometheus.labels`](@ref).
 - `label_names`: the label names for the family. Label names can be given as either of the
   following (typically matching the methods label values will be given later, see
   [`Prometheus.labels`](@ref)):
    - a tuple of symbols or strings, e.g. `(:target, :status_code)` or
      `("target", "status_code")`
    - a named tuple type, e.g. `@NamedTuple{target::String, status_code::Int}` where the
      names are used as the label names
    - a custom struct type, e.g. `RequestLabels` defined as
      ```julia
      struct RequestLabels
          target::String
          status_code::Int
      end
      ```
      where the field names are used for the label names.

Label names must be unique. Histogram families must not use `le`, which is reserved for
bucket boundaries.

**Keyword arguments**
 - `registry :: Prometheus.CollectorRegistry`: the registry in which to register the
   collector. If not specified the default registry is used. Pass `registry = nothing` to
   skip registration.
 - `kwargs...`: any extra keyword arguments required for `C`s constructor, see
   [`Prometheus.labels`](@ref).

**Methods**
 - [`Prometheus.labels`](@ref): get or create the collector for a specific set of labels.
 - [`Prometheus.remove`](@ref): remove the collector for a specific set of labels.
 - [`Prometheus.clear`](@ref): remove all collectors in the family.

# Examples
```julia
# Construct a family of Counters
counter_family = Prometheus.Family{Counter}(
    "http_requests", "Number of HTTP requests", (:target, :status_code),
)

# Increment the counter for the labels `target="/api"` and `status_code=200`
Prometheus.inc(Prometheus.labels(counter_family, (target="/api", status_code=200)))
```
"""
Family{C}(::String, ::String, ::Any; kwargs...) where {C}

function metric_names(family::Family{C}) where {C}
    return metric_names(C, family.metric_name)
end

"""
    Prometheus.labels(family::Family{C}, label_values) where C

Get or create the collector of type `C` from the family corresponding to the labels given by
`label_values`. If no collector exist for the input labels a new one is created by invoking
the `C` constructor as `C(name, help, args...; kwargs..., registry=nothing)`, where `name`,
`help`, `args...`, and `kwargs...` are the arguments from the family constructor, see
[`Family`](@ref).

Similarly to when creating the [`Family`](@ref), `label_values` can be given as either of
the following:
 - a tuple, e.g. `("/api", 200)`
 - a named tuple with names matching the label names, e.g.`(target="/api", status_code=200)`
 - a struct instance with field names matching the label names , e.g.
   `RequestLabels("/api", 200)`

All non-string values (e.g. `200` in the examples above) are stringified using `string`.

!!! tip
    `Base.getindex` is overloaded to have the meaning of `Prometheus.labels` for the family
    collector: `family[label_values]` is equivalent to
    `Prometheus.labels(family, label_values)`.

!!! note
    This method does an acquire/release of a lock, and a dictionary lookup, to find the
    collector matching the label names. For typical applications this overhead does not
    matter (below 100ns for some basic benchmarks) but it is safe to cache the returned
    collector if required.
"""
function labels(family::Family{C, N}, label_values) where {C, N}
    labels = make_label_values(family.label_names, label_values)::LabelValues{N}
    collector = @lock family.lock get!(family.children, labels) do
        family.constructor()::C
    end
    return collector
end

# Support family[labels] as a cute way of extracting the collector
function Base.getindex(family::Family, label_values)
    return labels(family, label_values)
end

"""
    Prometheus.remove(family::Family, label_values)

Remove the collector corresponding to `label_values`. Effectively this resets the collector
since [`Prometheus.labels`](@ref) will recreate the collector when called with the same
label names.

Refer to [`Prometheus.labels`](@ref) for how to specify `label_values`.

!!! note
    This method invalidates cached collectors for the label names.
"""
function remove(family::Family{<:Any, N}, label_values) where {N}
    labels = make_label_values(family.label_names, label_values)::LabelValues{N}
    @lock family.lock delete!(family.children, labels)
    return
end

"""
    Prometheus.clear(family::Family)

Remove all collectors in the family. Effectively this resets the collectors since
[`Prometheus.labels`](@ref) will recreate them when needed.

!!! note
    This method invalidates all cached collectors.
"""
function clear(family::Family)
    @lock family.lock empty!(family.children)
    return
end

prometheus_type(::Type{Counter}) = "counter"
prometheus_type(::Type{Gauge}) = "gauge"
prometheus_type(::Type{Histogram}) = "histogram"
prometheus_type(::Type{Summary}) = "summary"

function collect!(metrics::Vector, family::Family{C}) where {C}
    type = prometheus_type(C)
    samples = Sample[]
    buf = Metric[]
    label_names = family.label_names
    @lock family.lock begin
        # Iterate children in a fixed order and emit each child's samples in the
        # order the child produced them. This preserves the numeric `le` ordering
        # that Histogram.collect! emits, which the spec requires ("le" MUST
        # appear in ascending numeric order); a final flat sort over the merged
        # (label_values..., le) tuple would clobber it since e.g.
        # "10.0" < "2.5" lexicographically.
        #
        # The outer sort itself is NOT required by the spec — neither the
        # Prometheus text format nor OpenMetrics mandates ordering between
        # different label sets, only that samples for the same label set are
        # grouped (which the block-per-child loop below already guarantees).
        # Alternatives if this ever shows up in a profile:
        #   - Use OrderedCollections.OrderedDict for `children` and sort! it in
        #     place, avoiding the Base.collect allocation.
        #   - Skip the sort entirely. Dict iteration order is stable across
        #     scrapes as long as the label set isn't churning (no inserts /
        #     removes trigger a rehash), so long-running exporters would see
        #     stable output anyway.
        child_pairs = Base.collect(family.children)
        sort!(child_pairs; by = p -> p[1].label_values)
        for (label_values, child) in child_pairs
            # collect!(...) the child, throw away the metric, but keep the samples
            child_metrics = collect!(resize!(buf, 0), child)
            @assert length(child_metrics) == 1 # TODO: maybe this should be supported?
            child_metric = child_metrics[1]
            @assert(child_metric.type == type)
            # Unwrap and rewrap samples with the labels
            child_samples = child_metric.samples
            if child_samples isa Sample
                push!(samples, Sample(child_samples.suffix, label_names, label_values, child_samples.value; openmetrics = child_samples.openmetrics))
            else
                @assert(child_samples isa Vector{Sample})
                for child_sample in child_samples
                    if C === Histogram && (child_sample.label_names !== nothing) && (child_sample.label_values !== nothing)
                        # TODO: Only allow child samples to be labeled for Histogram
                        # collectors for now.
                        @assert(
                            length(child_sample.label_names.label_names) ==
                                length(child_sample.label_values.label_values)
                        )
                        # TODO: Bypass constructor verifications
                        merged_names = LabelNames((label_names.label_names..., child_sample.label_names.label_names...))
                        merged_values = LabelValues((label_values.label_values..., child_sample.label_values.label_values...))
                        push!(samples, Sample(child_sample.suffix, merged_names, merged_values, child_sample.value; openmetrics = child_sample.openmetrics))
                    else
                        @assert(
                            (child_sample.label_names === nothing) ===
                                (child_sample.label_values === nothing)
                        )
                        push!(samples, Sample(child_sample.suffix, label_names, label_values, child_sample.value; openmetrics = child_sample.openmetrics))
                    end
                end
            end
        end
    end
    push!(
        metrics,
        Metric(type, family.metric_name, family.help, samples),
    )
    return metrics
end


##############
# Exposition #
##############

# Wire-format families. `version` is currently carried only for content-type
# echoing during HTTP negotiation — the writer doesn't branch on it, because
# OpenMetrics 0.0.1 and 1.0.0 are byte-identical for everything we emit. If a
# future OpenMetrics/Prom text version introduces a wire change, add another
# constant and dispatch on `f.version` inside the writer for that format type.
abstract type MetricFormat end

struct PrometheusText <: MetricFormat
    version::VersionNumber
end
struct OpenMetrics <: MetricFormat
    version::VersionNumber
end

const PROM_TEXT_004 = PrometheusText(v"0.0.4")
const OPENMETRICS_TEXT_100 = OpenMetrics(v"1.0.0")

# In tuple-order preference. Ties in effective q-value during negotiation
# resolve to the earlier entry, so PROM_TEXT_004 stays the default when a
# client sends only `*/*` (or no Accept header). See `pick_format`.
const SUPPORTED_FORMATS = (PROM_TEXT_004, OPENMETRICS_TEXT_100)

media_type(::PrometheusText) = "text/plain"
media_type(::OpenMetrics) = "application/openmetrics-text"

content_type(f::MetricFormat) = "$(media_type(f)); version=$(f.version); charset=utf-8"

struct Sample
    suffix::Union{String, Nothing} # e.g. _count or _sum
    label_names::Union{LabelNames, Nothing}
    label_values::Union{LabelValues, Nothing}
    value::Float64
    openmetrics::Bool # Whether the sample can be emitted in OpenMetrics.
    function Sample(
            suffix::Union{String, Nothing},
            label_names::Union{Nothing, LabelNames{N}},
            label_values::Union{Nothing, LabelValues{N}},
            value::Real;
            openmetrics::Bool = true,
        ) where {N}
        @assert((label_names === nothing) === (label_values === nothing))
        return new(suffix, label_names, label_values, value, openmetrics)
    end
end

struct Metric
    type::String
    metric_name::String
    help::String
    # TODO: Union{Tuple{Sample}, Vector{Sample}} would always make this iterable.
    samples::Union{Sample, Vector{Sample}}
end

function print_escaped(io::IO, help::String, esc)
    for c in help
        if c in esc
            c == '\n' ? print(io, "\\n") : print(io, '\\', c)
        else
            print(io, c)
        end
    end
    return
end

# Print an integer-valued Float64 without a trailing `.0` (matching the Go
# reference client's `%g` shortest form), falling back to the float
# representation when the value would overflow `Int` on conversion. Purely
# cosmetic — the Prometheus text format accepts either "42" or "42.0".
function print_value(io::IO, val::Float64)
    if isinteger(val) && typemin(Int) <= val <= typemax(Int)
        print(io, Int(val))
    else
        print(io, val)
    end
    return
end

# Bucket upper-bound → `le` label value. OpenMetrics REQUIRES the last bucket
# to render as `+Inf` (not `Inf`); Prom text is lenient but `+Inf` is the
# canonical form every reference client emits, so use it unconditionally.
function format_bucket_boundary(x::Float64)
    x == Inf && return "+Inf"
    return string(x)
end

function expose_metric(io::IO, metric::Metric, format::MetricFormat = PROM_TEXT_004)
    # OpenMetrics: HELP/TYPE lines use the family base name (without `_total`);
    # counter sample lines always end in `_total`. If the user's Counter is
    # named `foo_total` (Prom text idiom), strip the suffix for HELP/TYPE so
    # the sample line stays `foo_total`, matching the Prom text ingested name.
    # Spec: "The MetricFamily name of a Counter MetricFamily MUST NOT include
    # the `_total` suffix."
    header_name, sample_name = if format isa OpenMetrics && metric.type == "counter"
        counter_names(metric.metric_name)
    else
        (metric.metric_name, metric.metric_name)
    end
    print(io, "# HELP ", header_name, " ")
    print_escaped(io, metric.help, ('\\', '\n'))
    println(io)
    println(io, "# TYPE ", header_name, " ", metric.type)
    samples = metric.samples
    if samples isa Sample
        format isa OpenMetrics && !samples.openmetrics && return
        # Single sample, no labels
        @assert(samples.label_names === nothing)
        @assert(samples.label_values === nothing)
        @assert(samples.suffix === nothing)
        val = samples.value
        print(io, sample_name, " ")
        print_value(io, val)
        println(io)
    else
        # Multiple samples, might have labels
        @assert(samples isa Vector{Sample})
        for sample in samples
            format isa OpenMetrics && !sample.openmetrics && continue
            # Print metric name (with `_total` for OpenMetrics counters)
            print(io, sample_name)
            # Print potential suffix
            if sample.suffix !== nothing
                print(io, sample.suffix)
            end
            # Print potential labels
            label_names = sample.label_names
            label_values = sample.label_values
            @assert((label_names === nothing) === (label_values === nothing))
            if label_names !== nothing && label_values !== nothing
                first = true
                print(io, "{")
                for (name, value) in zip(label_names.label_names, label_values.label_values)
                    first || print(io, ",")
                    print(io, name, "=\"")
                    print_escaped(io, value, ('\\', '\"', '\n'))
                    print(io, "\"")
                    first = false
                end
                print(io, "}")
            end
            # Print the value
            print(io, " ")
            print_value(io, sample.value)
            println(io)
        end
    end
    return
end

"""
    Prometheus.expose(file::String, reg::CollectorRegistry = DEFAULT_REGISTRY)

Export all metrics in `reg` by writing them to the file `file`.
"""
function expose(path::String, reg::CollectorRegistry = DEFAULT_REGISTRY)
    dir = dirname(path)
    mkpath(dir)
    mktemp(dirname(path)) do tmp_path, tmp_io
        expose_io(tmp_io, reg)
        close(tmp_io)
        mv(tmp_path, path; force = true)
    end
    return
end

"""
    expose(io::IO, reg::CollectorRegistry = DEFAULT_REGISTRY)

Export all metrics in `reg` by writing them to the I/O stream `io`.
"""
function expose(io::IO, reg::CollectorRegistry = DEFAULT_REGISTRY)
    return expose_io(io, reg)
end

function expose_io(io::IO, reg::CollectorRegistry, format::MetricFormat = PROM_TEXT_004)
    # Collect all metrics
    metrics = Metric[]
    @lock reg.lock begin
        for collector in reg.collectors
            collect!(metrics, collector)
        end
    end
    sort!(metrics; by = metric -> metric.metric_name)
    # Write to IO
    buf = IOBuffer()
    for metric in metrics
        expose_metric(buf, metric, format)
        write(io, take!(buf))
    end
    # OpenMetrics REQUIRES an `# EOF` trailer.
    if format isa OpenMetrics
        write(io, "# EOF\n")
    end
    return
end

#######################
# HTTP.jl integration #
#######################

# RFC 9110 §12.5.1 content negotiation. Returns the highest-q supported format
# for this Accept header, or `nothing` (→ HTTP 406) if none matches.
#
# Absent/empty Accept means any media type is acceptable — we default to
# PROM_TEXT_004 to preserve pre-negotiation behavior. Ties in q resolve to the
# earlier entry in SUPPORTED_FORMATS (tuple-order preference).
#
# Version matching is exact string comparison against `string(f.version)`;
# `version` absent in the Accept entry is treated as "any", so a client that
# writes `application/openmetrics-text` (no version) still matches OpenMetrics
# 1.0.0. `charset` and other non-q parameters are ignored — Prometheus
# scrapers don't send them as filters in practice.
pick_format(http::HTTP.Stream) =
    pick_format(HTTP.header(http.message, "Accept"))

function pick_format(accept::AbstractString)::Union{MetricFormat, Nothing}
    isempty(strip(accept)) && return PROM_TEXT_004
    best_format = nothing
    best_q = 0.0
    for f in SUPPORTED_FORMATS
        q = accept_score(accept, f)
        if q > best_q
            best_q = q
            best_format = f
        end
    end
    return best_format
end

# Effective q-value for a single format `f` given an Accept header.
# 0.0 means "not acceptable" (either no matching entry, or the most-specific
# matching entry has q=0). Uses RFC precedence: the most-specific matching
# range's q wins over less specific ranges.
function accept_score(accept::AbstractString, f::MetricFormat)::Float64
    target_type, target_subtype = split(media_type(f), '/'; limit = 2)
    target_version = string(f.version)
    best_specificity = -1
    best_q = 0.0
    for entry in eachsplit(accept, ',')
        parts = eachsplit(entry, ';')
        media = split(lowercase(strip(first(parts))), '/'; limit = 2)
        length(media) == 2 || continue
        entry_type, entry_subtype = media
        q = 1.0
        version_param = nothing
        for param in Iterators.drop(parts, 1)
            kv = split(strip(param), '='; limit = 2)
            length(kv) == 2 || continue
            key = lowercase(strip(kv[1]))
            val = strip(kv[2])
            if length(val) >= 2 && first(val) == '"' && last(val) == '"'
                val = chop(val; head = 1, tail = 1)
            end
            if key == "q"
                q = something(tryparse(Float64, val), 0.0)
            elseif key == "version"
                version_param = val
            end
        end
        specificity = if entry_type == "*" && entry_subtype == "*"
            0
        elseif entry_type == target_type && entry_subtype == "*"
            1
        elseif entry_type == target_type && entry_subtype == target_subtype
            if version_param === nothing
                2
            elseif version_param == target_version
                3
            else
                -1
            end
        else
            -1
        end
        if specificity > best_specificity ||
                (specificity == best_specificity && q > best_q)
            best_specificity = specificity
            best_q = q
        end
    end
    return best_specificity >= 0 ? best_q : 0.0
end

function write_not_acceptable(io::IO)
    write(io, "406 Not Acceptable: server produces one of ")
    join(io, (content_type(f) for f in SUPPORTED_FORMATS), ", ")
    write(io, "\n")
    return
end

gzip_accepted(http::HTTP.Stream) =
    gzip_accepted(HTTP.header(http.message, "Accept-Encoding"))

function gzip_accepted(accept_encoding::AbstractString)
    # RFC 9110 §12.5.3: explicit gzip entry takes precedence over * wildcard.
    gzip_qvalue = nothing
    wildcard_qvalue = 0.0
    for enc in eachsplit(accept_encoding, ',')
        parts = eachsplit(enc, ';')
        coding = lowercase(strip(first(parts)))
        coding in ("gzip", "*") || continue
        qvalue = 1.0
        for param in Iterators.drop(parts, 1)
            kv = strip(param)
            if startswith(lowercase(kv), "q=")
                qvalue = something(tryparse(Float64, strip(kv[3:end])), 0.0)
            end
        end
        if coding == "gzip"
            gzip_qvalue = qvalue
        else
            wildcard_qvalue = qvalue
        end
    end
    return something(gzip_qvalue, wildcard_qvalue) > 0
end

# Minimal write-only wrapper around `HTTP.Stream` used as the sink for the gzip
# compressor. HTTP.jl 1.x's `unsafe_write(::HTTP.Stream, p, n)` returns the number
# of bytes written *including* chunked transfer-encoding framing, i.e. more than `n`,
# which breaks TranscodingStreams' buffer bookkeeping. This wrapper reports `n`.
struct HTTPStreamWriter <: IO
    http::HTTP.Stream
end
function Base.unsafe_write(w::HTTPStreamWriter, p::Ptr{UInt8}, n::UInt)
    unsafe_write(w.http, p, n)
    return Int(n)
end
Base.write(w::HTTPStreamWriter, x::UInt8) = unsafe_write(w, Ref(x), UInt(1))
Base.flush(w::HTTPStreamWriter) = flush(w.http)
Base.isopen(w::HTTPStreamWriter) = isopen(w.http)

"""
    expose(http::HTTP.Stream, reg::CollectorRegistry = DEFAULT_REGISTRY; kwargs...)

Export all metrics in `reg` by writing them to the HTTP stream `http`.

The caller is responsible for checking e.g. the HTTP method and URI target. For
HEAD requests this method do not write a body, however.
"""
function expose(http::HTTP.Stream, reg::CollectorRegistry = DEFAULT_REGISTRY; compress::Bool = true)
    # Signal to shared caches that the response depends on both Accept (format
    # picked / 406) and Accept-Encoding (gzip vs identity). RFC 9110 §12.5.5.
    HTTP.setheader(http, "Vary" => "Accept, Accept-Encoding")
    # Content negotiation: pick the highest-q supported format from Accept.
    format = pick_format(http)
    if format === nothing
        HTTP.setstatus(http, 406)
        HTTP.setheader(http, "Content-Type" => "text/plain; charset=utf-8")
        HTTP.startwrite(http)
        if http.message.method != "HEAD"
            write_not_acceptable(http)
        end
        return
    end
    # Compress by default if client supports it and user haven't disabled it
    if compress
        compress = gzip_accepted(http)
    end
    # Create the response
    HTTP.setstatus(http, 200)
    HTTP.setheader(http, "Content-Type" => content_type(format))
    if compress
        HTTP.setheader(http, "Content-Encoding" => "gzip")
    end
    HTTP.startwrite(http)
    # The user is responsible for making sure that e.g. target and method is
    # correct, but at least we skip writing the body for HEAD requests.
    if http.message.method != "HEAD"
        if compress
            # Compress directly into the HTTP stream. `stop_on_end = true` makes
            # `close(gzstream)` finish the gzip stream and free zlib resources
            # without closing `http` (requires TranscodingStreams >= 0.10.5).
            gzstream = GzipCompressorStream(HTTPStreamWriter(http); stop_on_end = true)
            try
                expose_io(gzstream, reg, format)
                close(gzstream)
            catch
                # Writing to `http` failed (e.g. client disconnect). Still close the
                # compressor to free zlib resources, but don't let a second error from
                # flushing to the broken stream mask the original one.
                try
                    close(gzstream)
                catch
                end
                rethrow()
            end
        else
            expose_io(http, reg, format)
        end
    end
    return
end

"""
    expose(req::HTTP.Request, reg::CollectorRegistry = DEFAULT_REGISTRY; compress::Bool = true) -> HTTP.Response

Export all metrics in `reg` as a `HTTP.Response` for the request `req`. This is useful
for request handler functions (e.g. with `HTTP.serve` or an `HTTP.Router`) as opposed to
stream handler functions (see `Prometheus.expose(::HTTP.Stream)`).

The response format is negotiated from the `Accept` header of `req`, and the body is
gzip-compressed if `compress = true` and the `Accept-Encoding` header of `req` allows
it. If no supported format is acceptable to the client a `406 Not Acceptable` response is
returned.

The caller is responsible for checking e.g. the HTTP method and URI target. For
HEAD requests the returned response has an empty body, however.

# Examples
```julia
using HTTP, Prometheus

router = HTTP.Router()
HTTP.register!(router, "GET", "/metrics", req -> Prometheus.expose(req))
server = HTTP.serve!(router, 8000)
```
"""
function expose(req::HTTP.Request, reg::CollectorRegistry = DEFAULT_REGISTRY; compress::Bool = true)
    is_head = req.method == "HEAD"
    # See expose(::HTTP.Stream) for details.
    headers = Pair{String, String}["Vary" => "Accept, Accept-Encoding"]
    format = pick_format(HTTP.header(req, "Accept"))
    if format === nothing
        push!(headers, "Content-Type" => "text/plain; charset=utf-8")
        body = is_head ? UInt8[] : Vector{UInt8}(sprint(write_not_acceptable))
        is_head || push!(headers, "Content-Length" => string(length(body)))
        return HTTP.Response(406, headers, body)
    end
    compress = compress && gzip_accepted(HTTP.header(req, "Accept-Encoding"))
    push!(headers, "Content-Type" => content_type(format))
    if compress
        push!(headers, "Content-Encoding" => "gzip")
    end
    # HEAD: return an empty body without a Content-Length header. Computing the body just to
    # report its length isn't worth it, and HTTP.jl 1.x would write a non-empty body to the
    # wire even for HEAD requests. Note that HTTP.jl 2.x currently sends
    # `Content-Length: 0` in this case, see https://github.com/JuliaWeb/HTTP.jl/issues/1581.
    if is_head
        body = UInt8[]
    else
        buf = IOBuffer()
        expose_io(buf, reg, format)
        body = take!(buf)
        if compress
            body = transcode(GzipCompressor, body)
        end
        # Set Content-Length explicitly: HTTP.jl 2.x would add it automatically, but
        # HTTP.jl 1.x would otherwise use chunked transfer encoding.
        push!(headers, "Content-Length" => string(length(body)))
    end
    return HTTP.Response(200, headers, body)
end

include("gc_collector.jl")
include("process_collector.jl")

# Default registry and collectors
const DEFAULT_REGISTRY = CollectorRegistry()
const GC_COLLECTOR = GCCollector(; registry = DEFAULT_REGISTRY)
const PROCESS_COLLECTOR = ProcessCollector(; registry = DEFAULT_REGISTRY)

end # module Prometheus
