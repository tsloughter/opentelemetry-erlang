-module(otel_propagator_baggage_SUITE).

-compile(export_all).

-include_lib("stdlib/include/assert.hrl").
-include_lib("common_test/include/ct.hrl").

all() ->
    [enforces_max_entries, enforces_max_entry_length,
     enforces_max_entry_length_is_bytes_not_graphemes, enforces_max_total_length,
     charges_a_separator_byte_between_accepted_entries,
     skips_malformed_members, skips_members_not_utf8, replaces_invalid_utf8,
     keeps_empty_values, keeps_context_when_nothing_is_valid,
     space_round_trips].

init_per_suite(Config) ->
    application:load(opentelemetry_api),
    Config.

end_per_suite(_Config) ->
    ok.

extract(Header) ->
    Carrier = [{<<"baggage">>, Header}],
    Ctx = otel_propagator_baggage:extract(otel_ctx:new(), Carrier,
                                          fun otel_propagator_text_map:default_carrier_keys/1,
                                          fun otel_propagator_text_map:default_carrier_get/2, []),
    otel_baggage:get_all(Ctx).

enforces_max_entries(_Config) ->
    Header = iolist_to_binary(lists:join(<<",">>,
                 [ [<<"k">>, integer_to_binary(I), <<"=v">>] || I <- lists:seq(1, 200) ])),
    Baggage = extract(Header),
    ?assertEqual(180, maps:size(Baggage)),
    ?assert(maps:is_key(<<"k1">>, Baggage)),
    ?assertNot(maps:is_key(<<"k181">>, Baggage)),
    ok.

enforces_max_entry_length(_Config) ->
    Big = binary:copy(<<"x">>, 5000),
    Header = <<"ok=1,big=", Big/binary>>,
    Baggage = extract(Header),
    ?assertEqual(1, maps:size(Baggage)),
    ?assert(maps:is_key(<<"ok">>, Baggage)),
    ?assertNot(maps:is_key(<<"big">>, Baggage)),
    ok.

enforces_max_entry_length_is_bytes_not_graphemes(_Config) ->
    Multibyte = unicode:characters_to_binary(lists:duplicate(2100, $\x{e9})), %% 2100 graphemes, 4200 bytes
    Header = <<"ok=1,u=", Multibyte/binary>>,
    Baggage = extract(Header),
    ?assertEqual(1, maps:size(Baggage)),
    ?assert(maps:is_key(<<"ok">>, Baggage)),
    ?assertNot(maps:is_key(<<"u">>, Baggage)),
    ok.

enforces_max_total_length(_Config) ->
    Header = iolist_to_binary(lists:join(<<",">>,
                 [ [<<"k">>, integer_to_binary(I), <<"=">>, binary:copy(<<"y">>, 200)]
                   || I <- lists:seq(1, 100) ])),
    Baggage = extract(Header),
    Size = maps:size(Baggage),
    ?assert(Size > 0 andalso Size < 100),
    ?assert(maps:is_key(<<"k1">>, Baggage)),
    ?assertNot(maps:is_key(<<"k100">>, Baggage)),
    ok.

charges_a_separator_byte_between_accepted_entries(_Config) ->
    FillerAPrefix = <<"filler_a=">>,
    FillerBPrefix = <<"filler_b=">>,
    SmallPair = <<"small=">>,
    FillerA = <<FillerAPrefix/binary, (binary:copy(<<"x">>, 4096 - byte_size(FillerAPrefix)))/binary>>,
    FillerBBytes = 8192 - byte_size(SmallPair) - byte_size(FillerA) - 1,
    FillerB = <<FillerBPrefix/binary, (binary:copy(<<"x">>, FillerBBytes - byte_size(FillerBPrefix)))/binary>>,
    Header = iolist_to_binary(lists:join(<<",">>, [FillerA, FillerB, SmallPair])),
    Baggage = extract(Header),
    ?assert(maps:is_key(<<"filler_a">>, Baggage)),
    ?assert(maps:is_key(<<"filler_b">>, Baggage)),
    ?assertNot(maps:is_key(<<"small">>, Baggage)),
    ok.

skips_malformed_members(_Config) ->
    Expected = #{<<"a">> => {<<"1">>, []},
                 <<"b">> => {<<"2">>, []}},
    [?assertEqual({Malformed, Expected},
                  {Malformed, extract(<<"a=1,", Malformed/binary, ",b=2">>)})
     || Malformed <- [<<"junk">>,          %% no `='
                      <<"=novalue">>,      %% no key
                      <<" ">>,
                      <<"c=%zz">>,         %% not hex digits
                      <<"%zz=3">>,
                      <<"c=3;meta=%zz">>]],
    ok.

%% the default carrier get function converts the header from latin1 to utf8 but
%% others can return the bytes as they were received
skips_members_not_utf8(_Config) ->
    [begin
         Header = <<"a=1,", NotUtf8/binary, ",b=2">>,
         Ctx = otel_propagator_baggage:extract(otel_ctx:new(), [],
                                               fun otel_propagator_text_map:default_carrier_keys/1,
                                               fun(<<"baggage">>, _) -> Header end, []),
         ?assertEqual({NotUtf8, #{<<"a">> => {<<"1">>, []},
                                  <<"b">> => {<<"2">>, []}}},
                      {NotUtf8, otel_baggage:get_all(Ctx)})
     end || NotUtf8 <- [<<255>>, <<"c=", 255>>, <<"c=x", 255>>, <<255, "=3">>]],
    ok.

replaces_invalid_utf8(_Config) ->
    ?assertEqual(#{<<"a">> => {<<"x", 16#FFFD/utf8, "y">>, []},
                   <<"b">> => {<<"z", 16#FFFD/utf8>>, []}},
                 extract(<<"a=x%ffy,b=z%e2%82">>)),
    ok.

keeps_empty_values(_Config) ->
    ?assertEqual(#{<<"a">> => {<<>>, []},
                   <<"b">> => {<<>>, [<<"meta">>]},
                   <<"c">> => {<<"3">>, []}},
                 extract(<<"a=,b=;meta,c=3">>)),
    ok.

keeps_context_when_nothing_is_valid(_Config) ->
    Ctx = otel_baggage:set_to(otel_ctx:new(), #{<<"existing">> => <<"value">>}),
    Ctx1 = otel_propagator_baggage:extract(Ctx, [{<<"baggage">>, <<"junk">>}],
                                           fun otel_propagator_text_map:default_carrier_keys/1,
                                           fun otel_propagator_text_map:default_carrier_get/2, []),
    ?assertEqual(otel_baggage:get_all(Ctx), otel_baggage:get_all(Ctx1)),
    ok.

space_round_trips(_Config) ->
    Ctx = otel_baggage:set_to(otel_ctx:new(), #{<<"key">> => <<"a b+c">>}),
    [{<<"baggage">>, Header}] =
        otel_propagator_baggage:inject(Ctx, [],
                                       fun otel_propagator_text_map:default_carrier_set/3, []),
    ?assertEqual(<<"key=a%20b%2Bc">>, Header),
    ?assertEqual(#{<<"key">> => {<<"a b+c">>, []}}, extract(Header)),
    ok.
