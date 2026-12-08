-module(otel_propagation_SUITE).

-compile(export_all).

%% These tests include invalid metadata entries to verify they are dropped.
-eqwalizer({nowarn_function, propagation/1}).
-eqwalizer({nowarn_function, override_propagators/1}).

-include_lib("stdlib/include/assert.hrl").
-include_lib("common_test/include/ct.hrl").

-include_lib("opentelemetry_api/include/opentelemetry.hrl").
-include_lib("opentelemetry_api/include/otel_tracer.hrl").
-include("otel_tracer.hrl").
-include("otel_span.hrl").
-include("otel_test_utils.hrl").
-include("otel_sampler.hrl").
-include("otel_span_ets.hrl").

all() ->
    [override_propagators,
     random_flag,
     random_flag_custom_id_generator,
     {group, w3c},
     {group, b3multi},
     {group, b3}].

groups() ->
    [{w3c, [], [propagation]},
     {b3multi, [], [propagation]},
     {b3, [], [propagation]}].

init_per_suite(Config) ->
    application:load(opentelemetry),
    application:set_env(opentelemetry, processors, [{otel_batch_processor, #{scheduled_delay_ms => 1,
                                                                             exporter => none}}]),
    {ok, _} = application:ensure_all_started(opentelemetry),
    Config.

end_per_suite(_Config) ->
    application:unload(opentelemetry),
    ok.

init_per_group(Propagator, Config) when Propagator =:= w3c ;
                                        Propagator =:= b3multi ;
                                        Propagator =:= b3 ->
    %% start in group as well since we must stop it after each group run
    {ok, _} = application:ensure_all_started(opentelemetry),

    case Propagator of
        w3c ->
            CompositePropagator = otel_propagator_text_map_composite:create([baggage, trace_context]),
            opentelemetry:set_text_map_propagator(CompositePropagator);
        b3multi ->
            CompositePropagator = otel_propagator_text_map_composite:create([baggage, b3multi]),
            opentelemetry:set_text_map_propagator(CompositePropagator);
        b3 ->
            CompositePropagator = otel_propagator_text_map_composite:create([baggage, b3]),
            opentelemetry:set_text_map_propagator(CompositePropagator)
    end,

    [{propagator, Propagator} | Config].

end_per_group(_, _Config) ->
    _ = application:stop(opentelemetry).

propagation(Config) ->
    Propagator = ?config(propagator, Config),
    SpanCtx=#span_ctx{trace_id=TraceId,
                      span_id=SpanId} = ?start_span(<<"span-1">>),
    ?set_current_span(SpanCtx),

    %% sampled and random flags are set for a root span of the default id generator
    ?assertMatch(#span_ctx{trace_flags=3}, ?current_span_ctx),
    ?assertMatch(#span_ctx{is_recording=true}, ?current_span_ctx),


    otel_baggage:set("key-1", <<"value=1">>, []),
    %% TODO: should the whole baggage entry be dropped if metadata is bad?
    %% drop bad metadata (the `1').
    otel_baggage:set(<<"key-2">>, <<"value-2">>,
                     [<<"metadata">>, 1,
                      {<<"md-k-1">>, <<"md-v-1">>}]),
    %% drop baggage with bad value
    otel_baggage:set(<<"key-3">>, value3),

    Headers = otel_propagator_text_map:inject([{<<"existing-header">>, <<"I exist">>}]),

    EncodedTraceId = io_lib:format("~32.16.0b", [TraceId]),
    EncodedSpanId = io_lib:format("~16.16.0b", [SpanId]),

    ?assertListsEqual([{<<"baggage">>, <<"key-2=value-2;metadata;md-k-1=md-v-1,key-1=value%3D1">>},
                       {<<"existing-header">>, <<"I exist">>} |
                       trace_context(Propagator, EncodedTraceId, EncodedSpanId)], Headers),

    otel_span:end_span(SpanCtx),

    ?assertEqual(#{<<"key-1">> => {<<"value=1">>, []},
                   <<"key-2">> => {<<"value-2">>, [<<"metadata">>, {<<"md-k-1">>, <<"md-v-1">>}]}},
                 otel_baggage:get_all()),

    %% ?end_span doesn't remove the span from the context
    ?assertEqual(SpanCtx, ?current_span_ctx),
    ?set_current_span(undefined),
    ?assertEqual(undefined, ?current_span_ctx),

    %% clear our baggage from the context to test extraction
    otel_baggage:clear(),
    ?assertEqual(#{}, otel_baggage:get_all()),

    %% make header keys uppercase to validate the extractor is case insensitive
    BinaryHeaders = [{string:uppercase(Key), iolist_to_binary(Value)} || {Key, Value} <- Headers],
    otel_propagator_text_map:extract(BinaryHeaders),

    ?assertEqual(#{<<"key-1">> => {<<"value=1">>, []},
                   <<"key-2">> => {<<"value-2">>, [<<"metadata">>, {<<"md-k-1">>, <<"md-v-1">>}]}},
                 otel_baggage:get_all()),

    %% extracted remote spans are set to the active span
    %% but with `is_recording' false
    ?assertMatch(#span_ctx{is_recording=false}, ?current_span_ctx),

    #span_ctx{trace_id=TraceId2,
              span_id=_SpanId2} = ?start_span(<<"span-2">>),

    %% new span should be a child of the extracted span
    ?assertEqual(TraceId, TraceId2),

    ok.

random_flag(_Config) ->
    otel_ctx:clear(),
    Extract = fun(Flags) ->
                      otel_propagator_trace_context:extract(
                        otel_ctx:new(),
                        [{<<"traceparent">>,
                          <<"00-3c2cb76f96e2525a48fc2f63cd27d288-4638fc791c8ecba3-", Flags/binary>>}],
                        fun otel_propagator_text_map:default_carrier_keys/1,
                        fun otel_propagator_text_map:default_carrier_get/2, [])
              end,
    Inject = fun(SpanCtx) ->
                     Ctx = otel_tracer:set_current_span(otel_ctx:new(), SpanCtx),
                     [{<<"traceparent">>, TraceParent}] =
                         otel_propagator_trace_context:inject(
                           Ctx, [], fun otel_propagator_text_map:default_carrier_set/3, []),
                     binary:part(TraceParent, byte_size(TraceParent), -2)
             end,
    Tracer = opentelemetry:get_tracer(),

    %% the default id generator creates random trace ids so root spans have the random flag
    Root = otel_tracer:start_span(otel_ctx:new(), Tracer, <<"root">>, #{}),
    ?assertMatch(#span_ctx{trace_flags=3}, Root),
    ?assert(?IS_RANDOM(Root#span_ctx.trace_flags)),
    ?assertEqual(<<"03">>, Inject(Root)),

    %% local child inherits the random flag along with the trace id
    LocalChild = otel_tracer:start_span(otel_tracer:set_current_span(otel_ctx:new(), Root),
                                        Tracer, <<"local-child">>, #{}),
    ?assertMatch(#span_ctx{trace_flags=3}, LocalChild),

    %% the random flag of a remote parent is kept, whether it is sampled or not
    lists:foreach(fun({ParentFlags, ChildFlags}) ->
                          Child = otel_tracer:start_span(Extract(ParentFlags), Tracer, <<"child">>, #{}),
                          ?assertMatch({ParentFlags, #span_ctx{trace_flags=ChildFlags}},
                                       {ParentFlags, Child}),
                          ?assertEqual(ParentFlags, Inject(Child))
                  end, [{<<"00">>, 0}, {<<"01">>, 1}, {<<"02">>, 2}, {<<"03">>, 3}]),

    %% the random flag is preserved independently when a sampler overrides the parent's sampled decision
    {TracerModule, TracerConfig=#tracer{}} = Tracer,
    AlwaysOnTracer = {TracerModule, TracerConfig#tracer{sampler=otel_sampler:new(always_on)}},
    AlwaysOffTracer = {TracerModule, TracerConfig#tracer{sampler=otel_sampler:new(always_off)}},
    lists:foreach(fun({ParentFlags, ChildFlags, ExpectedInject}) ->
                          Child = otel_tracer:start_span(Extract(ParentFlags), AlwaysOnTracer, <<"child">>, #{}),
                          ?assertMatch({ParentFlags, #span_ctx{trace_flags=ChildFlags}},
                                       {ParentFlags, Child}),
                          ?assertEqual(ExpectedInject, Inject(Child))
                  end, [{<<"00">>, 1, <<"01">>},
                        {<<"01">>, 1, <<"01">>},
                        {<<"02">>, 3, <<"03">>},
                        {<<"03">>, 3, <<"03">>}]),
    lists:foreach(fun({ParentFlags, ChildFlags, ExpectedInject}) ->
                          Child = otel_tracer:start_span(Extract(ParentFlags), AlwaysOffTracer, <<"child">>, #{}),
                          ?assertMatch({ParentFlags, #span_ctx{trace_flags=ChildFlags}},
                                       {ParentFlags, Child}),
                          ?assertEqual(ExpectedInject, Inject(Child))
                  end, [{<<"00">>, 0, <<"00">>},
                        {<<"01">>, 0, <<"00">>},
                        {<<"02">>, 2, <<"02">>},
                        {<<"03">>, 2, <<"02">>}]),

    ok.

random_flag_custom_id_generator(_Config) ->
    %% a generator that doesn't implement the optional callback is not assumed to be random
    ?assert(otel_id_generator:is_trace_id_random(otel_id_generator)),
    ?assertNot(otel_id_generator:is_trace_id_random(?MODULE)),

    %% whether the trace ids are random is resolved when the tracer is created
    ?assertMatch({_, #tracer{id_generator=otel_id_generator, trace_id_random=true}},
                 opentelemetry:get_tracer()),

    %% custom generators that export `is_trace_id_random/0' returning true or false
    meck:new(custom_random_id_gen, [non_strict]),
    meck:new(custom_non_random_id_gen, [non_strict]),
    try
        meck:expect(custom_random_id_gen, generate_trace_id, fun() -> 16#123 end),
        meck:expect(custom_random_id_gen, generate_span_id, fun() -> 16#456 end),
        meck:expect(custom_random_id_gen, is_trace_id_random, fun() -> true end),

        meck:expect(custom_non_random_id_gen, generate_trace_id, fun() -> 16#789 end),
        meck:expect(custom_non_random_id_gen, generate_span_id, fun() -> 16#def end),
        meck:expect(custom_non_random_id_gen, is_trace_id_random, fun() -> false end),

        ?assert(otel_id_generator:is_trace_id_random(custom_random_id_gen)),
        ?assertNot(otel_id_generator:is_trace_id_random(custom_non_random_id_gen)),

        NotRandomTracer = restart_with_id_generator(?MODULE),
        ?assertMatch({_, #tracer{id_generator=?MODULE, trace_id_random=false}}, NotRandomTracer),
        ?assertMatch(#span_ctx{trace_id=16#abc, trace_flags=1},
                     otel_tracer:start_span(otel_ctx:new(), NotRandomTracer, <<"span">>, #{})),

        meck:reset(custom_random_id_gen),
        CustomRandomTracer = restart_with_id_generator(custom_random_id_gen),
        ?assertMatch({_, #tracer{id_generator=custom_random_id_gen, trace_id_random=true}},
                     CustomRandomTracer),
        ?assertMatch(#span_ctx{trace_id=16#123, trace_flags=3},
                     otel_tracer:start_span(otel_ctx:new(), CustomRandomTracer, <<"span">>, #{})),
        ?assertMatch(#span_ctx{trace_id=16#123, trace_flags=3},
                     otel_tracer:start_span(otel_ctx:new(), CustomRandomTracer, <<"span">>, #{})),
        %% the generator is asked once, when the tracer is created, not for each root span
        ?assertEqual(1, meck:num_calls(custom_random_id_gen, is_trace_id_random, [])),
        ?assertEqual(2, meck:num_calls(custom_random_id_gen, generate_trace_id, [])),

        CustomNotRandomTracer = restart_with_id_generator(custom_non_random_id_gen),
        ?assertMatch({_, #tracer{id_generator=custom_non_random_id_gen, trace_id_random=false}},
                     CustomNotRandomTracer),
        ?assertMatch(#span_ctx{trace_id=16#789, trace_flags=1},
                     otel_tracer:start_span(otel_ctx:new(), CustomNotRandomTracer, <<"span">>, #{}))
    after
        %% back to the default id generator before the mocks are removed
        _ = application:stop(opentelemetry),
        application:unset_env(opentelemetry, id_generator),
        {ok, _} = application:ensure_all_started(opentelemetry),
        meck:unload(custom_random_id_gen),
        meck:unload(custom_non_random_id_gen)
    end,

    ?assertMatch({_, #tracer{id_generator=otel_id_generator, trace_id_random=true}},
                 opentelemetry:get_tracer()),

    ok.

%% restart the SDK with `IdGenerator' configured and return the new default tracer
restart_with_id_generator(IdGenerator) ->
    _ = application:stop(opentelemetry),
    application:set_env(opentelemetry, id_generator, IdGenerator),
    {ok, _} = application:ensure_all_started(opentelemetry),
    opentelemetry:get_tracer().

%% `otel_id_generator' callbacks, without the optional `is_trace_id_random/0'
generate_trace_id() ->
    16#abc.

generate_span_id() ->
    16#def.

override_propagators(_Config) ->
    SpanCtx=#span_ctx{} = ?start_span(<<"span-1">>),
    ?set_current_span(SpanCtx),

    %% sampled and random flags are set for a root span of the default id generator
    ?assertMatch(#span_ctx{trace_flags=3}, ?current_span_ctx),
    ?assertMatch(#span_ctx{is_recording=true}, ?current_span_ctx),


    otel_baggage:set("key-1", <<"value=1">>, []),
    %% TODO: should the whole baggage entry be dropped if metadata is bad?
    %% drop bad metadata (the `1').
    otel_baggage:set(<<"key-2">>, <<"value-2">>,
                     [<<"metadata">>, 1,
                      {<<"md-k-1">>, <<"md-v-1">>}]),
    %% drop baggage with bad value
    otel_baggage:set(<<"key-3">>, value3),

    Headers = otel_propagator_text_map:inject({otel_propagator_baggage, []}, [{<<"existing-header">>, <<"I exist">>}]),

    %% the manually set propagators does not include trace_context or b3multi
    %% so header must only have the existing-header and the baggage
    ?assertListsEqual([{<<"baggage">>, <<"key-2=value-2;metadata;md-k-1=md-v-1,key-1=value%3D1">>},
                       {<<"existing-header">>, <<"I exist">>}], Headers),

    otel_span:end_span(SpanCtx),

    ?assertEqual(#{<<"key-1">> => {<<"value=1">>, []},
                   <<"key-2">> => {<<"value-2">>, [<<"metadata">>, {<<"md-k-1">>, <<"md-v-1">>}]}},
                 otel_baggage:get_all()),

    %% ?end_span doesn't remove the span from the context
    ?assertEqual(SpanCtx, ?current_span_ctx),
    ?set_current_span(undefined),
    ?assertEqual(undefined, ?current_span_ctx),

    %% clear our baggage from the context to test extraction
    otel_baggage:clear(),
    ?assertEqual(#{}, otel_baggage:get_all()),

    %% make header keys uppercase to validate the extractor is case insensitive
    BinaryHeaders = [{string:uppercase(Key), iolist_to_binary(Value)} || {Key, Value} <- Headers],
    otel_propagator_text_map:extract({otel_propagator_baggage, []}, BinaryHeaders),

    ?assertEqual(#{<<"key-1">> => {<<"value=1">>, []},
                   <<"key-2">> => {<<"value-2">>, [<<"metadata">>, {<<"md-k-1">>, <<"md-v-1">>}]}},
                 otel_baggage:get_all()),

    %% no trace extractor used so current span ctx remains undefined
    ?assertEqual(undefined, ?current_span_ctx),

    ok.

%%

assert_all_exported(Tid, SpanCtxs) ->
    [assert_exported(Tid, SpanCtx) || SpanCtx <- SpanCtxs].

assert_exported(Tid, #span_ctx{trace_id=TraceId,
                               span_id=SpanId}) ->
    ?UNTIL_NOT_EQUAL([], ets:match_object(Tid, #span{trace_id=TraceId,
                                                     span_id=SpanId,
                                                     _='_'})).

assert_not_exported(Tid, #span_ctx{trace_id=TraceId,
                                   span_id=SpanId}) ->
    %% sleep so exporter has run before we check
    %% since we can't do like when checking it exists with UNTIL
    timer:sleep(100),
    ?assertMatch([], ets:match(Tid, #span{trace_id=TraceId,
                                          span_id=SpanId,
                                          _='_'})).

trace_context(w3c, EncodedTraceId, EncodedSpanId) ->
    [{<<"traceparent">>,
     iolist_to_binary([<<"00">>, "-", EncodedTraceId,"-", EncodedSpanId, "-", <<"03">>])}];
trace_context(b3multi, EncodedTraceId, EncodedSpanId) ->
    [{<<"X-B3-Sampled">>, <<"1">>},
     {<<"X-B3-SpanId">>, iolist_to_binary(EncodedSpanId)},
     {<<"X-B3-TraceId">>, iolist_to_binary(EncodedTraceId)}];
trace_context(b3, EncodedTraceId, EncodedSpanId) ->
    [{<<"b3">>,
      iolist_to_binary([EncodedTraceId, "-", EncodedSpanId, "-", <<"1">>])}].
