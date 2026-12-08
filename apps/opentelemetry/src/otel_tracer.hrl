%% This record is for the data of a named tracer.
%% The `tracer' contains the modules to use for span creation,
%% the sampler to use at creation time and the processors to
%% run `OnStart' and `OnEnd'.
%% See OpenTelemetry Tracer spec: https://github.com/open-telemetry/opentelemetry-specification/blob/v1.8.0/specification/trace/sdk.md#tracer-creation
-record(tracer,
        {
         module                  :: module(),
         on_start_processors     :: fun((otel_ctx:t(), opentelemetry:span()) -> opentelemetry:span()),
         on_end_processors       :: fun((opentelemetry:span()) -> boolean() | {error, term()}),
         sampler                 :: otel_sampler:t(),
         id_generator            :: otel_id_generator:t(),
         %% whether `id_generator' creates trace ids that meet the W3C Trace
         %% Context Level 2 randomness requirements. Resolved once when the
         %% tracer is created instead of for every root span.
         trace_id_random = false :: boolean(),
         instrumentation_scope   :: otel_tracer_server:instrumentation_scope() | undefined
        }).
-type tracer() :: #tracer{}.
