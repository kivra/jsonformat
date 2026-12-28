%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%%% Copyright (c) 2020, Kivra
%%%
%%% Permission to use, copy, modify, and/or distribute this software for any
%%% purpose with or without fee is hereby granted, provided that the above
%%% copyright notice and this permission notice appear in all copies.
%%%
%%% THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
%%% WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
%%% MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
%%% ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
%%% WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
%%% ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
%%% OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
%%%
%%% @doc Custom formatter for the Erlang OTP logger application which
%%%      outputs single-line JSON formatted data
%%% @end
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

%%%_* Module declaration ===============================================
-module(jsonformat).

%%%_* Exports ==========================================================
-export([format/2]).
-export([system_time_to_iso8601/1]).
-export([system_time_to_iso8601_nano/1]).

%%%_* Types ============================================================
-type config() :: #{
    redact => boolean() | [otp | error_logger],
    redact_fun => fun((term()) -> term()),
    new_line => boolean(),
    new_line_type => nl | crlf | cr | unix | windows | macos9,
    key_mapping => #{atom() => atom()},
    format_funs => #{atom() => fun((_) -> _)}
}.

-export_type([config/0]).

%%%_* Macros ===========================================================
%%%_* Options ----------------------------------------------------------
-define(NEW_LINE, false).

-define(UNREDACTABLE, <<"jsonformat could not redact this log event, so its content was dropped">>).

%%%_* Code =============================================================
%%%_ * API -------------------------------------------------------------
-spec format(logger:log_event(), config()) -> unicode:chardata().
format(Map = #{msg := {report, KeyVal}}, Config) when is_list(KeyVal) ->
    format(Map#{msg := {report, maps:from_list(KeyVal)}}, Config);
format(Map, Config) ->
    Class = redact_class(Map),
    case redacts(Class, Config) of
        true -> format_redacted(Class, Map, Config);
        false -> format_event(Map, Config)
    end.

%%% Useful for converting logger:timestamp() to a readable timestamp.
-spec system_time_to_iso8601(integer()) -> binary().
system_time_to_iso8601(Epoch) ->
    system_time_to_iso8601(Epoch, microsecond).

-spec system_time_to_iso8601_nano(integer()) -> binary().
system_time_to_iso8601_nano(Epoch) ->
    system_time_to_iso8601(1000 * Epoch, nanosecond).

-spec system_time_to_iso8601(integer(), erlang:time_unit()) -> binary().
system_time_to_iso8601(Epoch, Unit) ->
    binary:list_to_bin(calendar:system_time_to_rfc3339(Epoch, [{unit, Unit}, {offset, "Z"}])).

%%%_* Private functions ================================================
format_event(
    #{msg := {report, #{format := Format, args := Args, label := {error_logger, _}}}} = Map, Config
) ->
    %% for backwards compatibility: handles calls to old error_logger:*_msg(...)
    Report = #{text => io_lib:format(Format, Args)},
    format_event(Map#{msg := {report, Report}}, Config);
format_event(#{level := Level, msg := {report, Msg}, meta := Meta}, Config) when is_map(Msg) ->
    Data0 = merge_meta(Msg, Meta#{level => Level}, Config),
    Data1 = apply_key_mapping(Data0, Config),
    Data2 = apply_format_funs(Data1, Config),
    encode(pre_encode(Data2, Config), Config);
format_event(Map = #{msg := {string, String}}, Config) ->
    Report = #{text => unicode:characters_to_binary(String)},
    format_event(Map#{msg := {report, Report}}, Config);
format_event(Map = #{msg := {Format, Terms}}, Config) ->
    format_event(Map#{msg := {string, io_lib:format(Format, Terms)}}, Config).

%% A crashing formatter makes the logger print the event as it is, with the
%% default formatter. An event that should have been redacted must not get
%% that far, so a failure to redact or format it is logged in its place.
format_redacted(Class, Map, Config) ->
    try
        format_event(redact_event(Class, Map, redact_fun(Config)), Config)
    catch
        _:_ -> format_unredactable(Map, Config)
    end.

format_unredactable(#{msg := Msg} = Map, Config) ->
    Report =
        case Msg of
            {report, #{label := {Who, What} = Label}} when is_atom(Who), is_atom(What) ->
                #{text => ?UNREDACTABLE, label => Label};
            _ ->
                #{text => ?UNREDACTABLE}
        end,
    try
        format_event(Map#{msg := {report, Report}}, Config)
    catch
        %% not even the metadata could be formatted
        _:_ -> encode(#{text => ?UNREDACTABLE}, Config)
    end.

pre_encode(Data, Config) ->
    maps:fold(
        fun
            (K, V, Acc) when is_map(V) ->
                maps:put(jsonify(K), pre_encode(V, Config), Acc);
            % assume list of maps
            (K, Vs, Acc) when is_list(Vs), is_map(hd(Vs)) ->
                maps:put(jsonify(K), [pre_encode(V, Config) || V <- Vs, is_map(V)], Acc);
            (K, V, Acc) ->
                maps:put(jsonify(K), jsonify(V), Acc)
        end,
        maps:new(),
        Data
    ).

merge_meta(Msg, Meta0, Config) ->
    Meta1 = meta_without(Meta0, Config),
    Meta2 = meta_with(Meta1, Config),
    maps:merge(Msg, Meta2).

encode(Data, Config) ->
    Json = json:encode(Data),
    case new_line(Config) of
        true -> [Json, new_line_type(Config)];
        false -> Json
    end.

jsonify(A) when is_atom(A) -> A;
jsonify(B) when is_binary(B) ->
    try
        json:encode(B),
        B
    catch
        error:{invalid_byte, _} ->
            print_term_to_binary(B);
        error:unexpected_end ->
            print_term_to_binary(B)
    end;
jsonify(I) when is_integer(I) -> I;
jsonify(F) when is_float(F) -> F;
jsonify(B) when is_boolean(B) -> B;
jsonify(P) when is_pid(P) -> jsonify(pid_to_list(P));
jsonify(P) when is_port(P) -> jsonify(port_to_list(P));
jsonify(F) when is_function(F) -> jsonify(erlang:fun_to_list(F));
jsonify(L) when is_list(L) ->
    try
        S = list_to_binary(L),
        json:encode(S),
        S
    catch
        error:{invalid_byte, _} ->
            print_term_to_binary(L);
        error:unexpected_end ->
            print_term_to_binary(L);
        error:badarg ->
            print_term_to_binary(L)
    end;
jsonify({M, F, A}) when is_atom(M), is_atom(F), is_integer(A) ->
    <<(a2b(M))/binary, $:, (a2b(F))/binary, $/, (integer_to_binary(A))/binary>>;
jsonify(Any) ->
    print_term_to_binary(Any).

print_term_to_binary(B) ->
    unicode:characters_to_binary(io_lib:format("~0p", [B])).

a2b(A) -> atom_to_binary(A, utf8).

apply_format_funs(Data, #{format_funs := Callbacks}) ->
    maps:fold(
        fun
            (K, Fun, Acc) when is_map_key(K, Data) -> maps:update_with(K, Fun, Acc);
            (_, _, Acc) -> Acc
        end,
        Data,
        Callbacks
    );
apply_format_funs(Data, _) ->
    Data.

apply_key_mapping(Data, #{key_mapping := Mapping}) ->
    DataOnlyMapped =
        maps:fold(
            fun
                (K, V, Acc) when is_map_key(K, Data) -> Acc#{V => maps:get(K, Data)};
                (_, _, Acc) -> Acc
            end,
            #{},
            Mapping
        ),
    DataNoMapped = maps:without(maps:keys(Mapping), Data),
    maps:merge(DataNoMapped, DataOnlyMapped);
apply_key_mapping(Data, _) ->
    Data.

new_line(Config) -> maps:get(new_line, Config, ?NEW_LINE).

new_line_type(#{new_line_type := nl}) -> <<"\n">>;
new_line_type(#{new_line_type := unix}) -> <<"\n">>;
new_line_type(#{new_line_type := crlf}) -> <<"\r\n">>;
new_line_type(#{new_line_type := windows}) -> <<"\r\n">>;
new_line_type(#{new_line_type := cr}) -> <<"\r">>;
new_line_type(#{new_line_type := macos9}) -> <<"\r">>;
new_line_type(_Default) -> <<"\n">>.

meta_without(Meta, Config) ->
    maps:without(maps:get(meta_without, Config, [report_cb]), Meta).

meta_with(Meta, #{meta_with := Ks}) ->
    maps:with(Ks, Meta);
meta_with(Meta, _ConfigNotPresent) ->
    Meta.

%% The class of an event whose content nobody chose: a report that Erlang/OTP
%% or a library writes when a process crashes or a supervisor acts, or a
%% message that prints a term as it is. Any other event is trusted to hold
%% only what its caller meant to log.
redact_class(#{msg := {report, #{label := {error_logger, _}, format := _, args := _}}}) ->
    %% calls to old error_logger:*_msg(...), which is how Cowboy and Ranch log
    error_logger;
redact_class(#{
    msg := {report, #{label := {error_logger, _}}},
    meta := #{error_logger := #{type := Type}}
}) when Type =:= supervisor_report; Type =:= crash_report; Type =:= progress ->
    %% the report types of SASL, which a library with a supervisor of its own
    %% still sends through error_logger:*_report(Type, Report)
    error_logger;
redact_class(#{msg := {report, #{label := {Who, _What}}}}) when
    Who =:= supervisor;
    Who =:= application_controller;
    Who =:= proc_lib;
    Who =:= gen_server;
    Who =:= gen_event;
    Who =:= gen_fsm;
    Who =:= gen_statem
->
    otp;
redact_class(#{msg := {report, _}}) ->
    %% not an OTP report - should trust the caller here
    none;
redact_class(#{msg := {string, _}}) ->
    none;
redact_class(#{msg := {_Format, _Terms}, meta := #{error_logger := #{emulator := true}}}) ->
    %% error reports generated by the runtime system
    otp;
redact_class(_) ->
    none.

redacts(none, _Config) ->
    false;
redacts(Class, Config) ->
    case maps:get(redact, Config, true) of
        false -> false;
        Classes when is_list(Classes) -> lists:member(Class, Classes);
        _ -> true
    end.

redact_fun(Config) ->
    maps:get(redact_fun, Config, fun redact/1).

%% In the functions below, R is the fun that redacts a term of unknown content:
%% redact/1, unless the option redact_fun names another.
redact_event(error_logger, #{msg := {report, #{format := Format, args := Args}}} = Map, R) ->
    Map#{msg := {report, #{text => redact_format(Format, Args, R)}}};
redact_event(_Class, #{msg := {report, Msg}} = Map, R) ->
    Map#{msg := {report, maps:map(fun(K, V) -> redact_otp_map(K, V, R) end, Msg)}};
redact_event(otp, #{msg := {Format, Terms}} = Map, R) ->
    Terms1 =
        case {Format, Terms} of
            {"Error in" ++ _, [Pid, Reason]} when is_pid(Pid) ->
                [Pid, redact_reason(Reason, R)];
            {"Error in" ++ _, [Pid, Node, Reason]} when is_pid(Pid), is_atom(Node) ->
                [Pid, Node, redact_reason(Reason, R)];
            _ ->
                redact_list(Terms, R)
        end,
    Map#{msg := {Format, Terms1}}.

%% Only what is given to a directive that prints any term (~p, ~P, ~w, ~W) is
%% redacted. Such a message prints a term whose content its author did not
%% know, while a ~s prints a string that the author chose to log.
redact_format(Format, Args, R) ->
    io_lib:build_text([redact_directive(D, R) || D <- io_lib:scan_format(Format, Args)]).

redact_directive(#{control_char := C, args := [Term | Depth]} = Directive, R) when
    C =:= $p; C =:= $P; C =:= $w; C =:= $W
->
    Directive#{args := [redact_reason(Term, R) | Depth]};
redact_directive(Other, _R) ->
    Other.

%% handles generic "reports" (maps) in OTP gen_servers, supervisors, etc.
redact_otp_map(report, Val, R) ->
    redact_otp_report(Val, R);
redact_otp_map(reason, {_, _, _} = Triple, R) ->
    %% the gen_statem module uses this format for the reason field
    redact_triple(Triple, R);
redact_otp_map(reason, Val, R) ->
    redact_reason(Val, R);
redact_otp_map(_, Val, R) ->
    R(Val).

%% handles the 'report' sub-field (a key-value list) in OTP report maps (there
%% may also be nested sublists, for example in proc_lib crash reports)
redact_otp_report([{K, V} | KVs], R) when is_atom(K) ->
    [redact_otp_report_entry(K, V, R) | redact_otp_report(KVs, R)];
redact_otp_report([L | KVs], R) when is_list(L) ->
    [redact_otp_report(L, R) | redact_otp_report(KVs, R)];
redact_otp_report([], _R) ->
    [];
redact_otp_report(Other, R) ->
    %% should not happen normally
    R(Other).

redact_otp_report_entry(reason, Reason, R) ->
    {reason, redact_reason(Reason, R)};
redact_otp_report_entry(error_info, Triple, R) ->
    {error_info, redact_triple(Triple, R)};
redact_otp_report_entry(Tag, {M, F, As}, R) when
    is_list(As), Tag =:= mfa orelse Tag =:= mfargs orelse Tag =:= initial_call
->
    {Tag, {M, F, redact_list(As, R)}};
redact_otp_report_entry(Tag, V, R) when Tag =:= offender; Tag =:= started ->
    %% recurse into KV sublist
    {Tag, redact_otp_report(V, R)};
redact_otp_report_entry(Tag, V, R) when
    Tag =:= messages; Tag =:= dictionary; Tag =:= links; Tag =:= ancestors
->
    %% recurse into plain sublist
    {Tag, redact_list(V, R)};
redact_otp_report_entry(K, V, R) ->
    {R(K), R(V)}.

%% preserving an outer list, which could be an improper list
redact_list([X | Xs], R) ->
    [R(X) | redact_list(Xs, R)];
redact_list([], _R) ->
    [];
redact_list(Other, R) ->
    R(Other).

%% error reasons like {badmatch, Value} the value should be redacted, and if
%% there is a pair of a reason and a stacktrace, we should handle them as such
redact_reason({Reason, [{M, F, A, Xs} | _] = Stack}, R) when
    is_atom(M), is_atom(F), is_list(Xs), is_integer(A) orelse is_list(A)
->
    {redact_reason(Reason, R), redact_stacktrace(Stack, R)};
redact_reason({Reason, [{F, A, Xs} | _] = Stack}, R) when
    is_function(F), is_list(Xs), is_integer(A) orelse is_list(A)
->
    {redact_reason(Reason, R), redact_stacktrace(Stack, R)};
redact_reason(A, _R) when is_atom(A) -> A;
redact_reason({A, V}, R) when is_atom(A) -> {A, R(V)};
redact_reason(V, R) ->
    R(V).

redact_triple({Class, Reason, Stack} = Triple, R) when is_atom(Class), is_list(Stack) ->
    case redact_reason({Reason, Stack}, R) of
        {Reason1, Stack1} ->
            {Class, Reason1, Stack1};
        _ ->
            R(Triple)
    end;
redact_triple(Other, R) ->
    R(Other).

%% we can't be sure we have a well formed stack trace here; it could come from
%% some call to exit({X,Y}) where Y happens to be a list, so we must analyze
%% each entry carefully and if it doesn't match, default to the generic redact
redact_stacktrace([{M, F, As, Xs} | Stack], R) when
    is_list(As), is_atom(M), is_atom(F), is_list(Xs)
->
    [{M, F, redact_list(As, R), redact_extra(Xs, R)} | redact_stacktrace(Stack, R)];
redact_stacktrace([{M, F, A, Xs} | Stack], R) when
    is_integer(A), is_atom(M), is_atom(F), is_list(Xs)
->
    [{M, F, A, redact_extra(Xs, R)} | redact_stacktrace(Stack, R)];
redact_stacktrace([{F, As, Xs} | Stack], R) when is_list(As), is_function(F), is_list(Xs) ->
    [{F, redact_list(As, R), redact_extra(Xs, R)} | redact_stacktrace(Stack, R)];
redact_stacktrace([{F, A, Xs} | Stack], R) when is_integer(A), is_function(F), is_list(Xs) ->
    [{F, A, redact_extra(Xs, R)} | redact_stacktrace(Stack, R)];
redact_stacktrace([], _R) ->
    [];
redact_stacktrace(Other, R) ->
    R(Other).

redact_extra([{file, F} = X | Xs], R) ->
    X1 =
        case io_lib:printable_unicode_list(F) of
            true -> X;
            false -> {file, R(F)}
        end,
    [X1 | redact_extra(Xs, R)];
redact_extra([{line, L} = X | Xs], R) when is_integer(L) ->
    [X | redact_extra(Xs, R)];
redact_extra([], _R) ->
    [];
redact_extra(Other, R) ->
    R(Other).

%% the generic redact function is very conservative
redact(B) when is_binary(B) -> <<"...">>;
redact([_ | _] = L) ->
    %% any list (even if deep or containing both integers and non-integers) is
    %% assumed to possibly represent text or other sensitive data
    case io_lib:printable_unicode_list(L) of
        true ->
            "...";
        false ->
            ['...']
    end;
redact(M) when is_map(M) ->
    maps:map(fun(_, V) -> redact(V) end, M);
redact(T) when is_tuple(T) ->
    list_to_tuple(lists:map(fun redact/1, tuple_to_list(T)));
redact(X) ->
    X.

%%%_* Tests ============================================================
-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

-define(assertJSONEqual(Expected, Actual),
    ?assertEqual(json:decode(Expected), json:decode(Actual))
).

format_test() ->
    ?assertJSONEqual(
        <<"{\"level\":\"alert\",\"text\":\"derp\"}">>,
        iolist_to_binary(format(#{level => alert, msg => {string, "derp"}, meta => #{}}, #{}))
    ),
    ?assertJSONEqual(
        <<"{\"herp\":\"derp\",\"level\":\"alert\"}">>,
        iolist_to_binary(
            format(#{level => alert, msg => {report, #{herp => derp}}, meta => #{}}, #{})
        )
    ).

format_funs_test() ->
    Config1 = #{
        format_funs => #{
            time => fun(Epoch) -> Epoch + 1 end,
            level => fun(alert) -> info end
        }
    },
    ?assertJSONEqual(
        <<"{\"level\":\"info\",\"text\":\"derp\",\"time\":2}">>,
        iolist_to_binary(
            format(#{level => alert, msg => {string, "derp"}, meta => #{time => 1}}, Config1)
        )
    ),

    Config2 = #{
        format_funs => #{
            time => fun(Epoch) -> Epoch + 1 end,
            foobar => fun(alert) -> info end
        }
    },
    ?assertJSONEqual(
        <<"{\"level\":\"alert\",\"text\":\"derp\",\"time\":2}">>,
        iolist_to_binary(
            format(#{level => alert, msg => {string, "derp"}, meta => #{time => 1}}, Config2)
        )
    ).

key_mapping_test() ->
    Config1 = #{
        key_mapping => #{
            level => lvl,
            text => message
        }
    },
    ?assertJSONEqual(
        <<"{\"lvl\":\"alert\",\"message\":\"derp\"}">>,
        iolist_to_binary(format(#{level => alert, msg => {string, "derp"}, meta => #{}}, Config1))
    ),

    Config2 = #{
        key_mapping => #{
            level => lvl,
            text => level
        }
    },
    ?assertJSONEqual(
        <<"{\"level\":\"derp\",\"lvl\":\"alert\"}">>,
        iolist_to_binary(format(#{level => alert, msg => {string, "derp"}, meta => #{}}, Config2))
    ),

    Config3 = #{
        key_mapping => #{
            level => lvl,
            foobar => level
        }
    },
    ?assertJSONEqual(
        <<"{\"lvl\":\"alert\",\"text\":\"derp\"}">>,
        iolist_to_binary(format(#{level => alert, msg => {string, "derp"}, meta => #{}}, Config3))
    ),

    Config4 = #{
        key_mapping => #{time => timestamp},
        format_funs => #{timestamp => fun(T) -> T + 1 end}
    },
    ?assertJSONEqual(
        <<"{\"level\":\"alert\",\"text\":\"derp\",\"timestamp\":2}">>,
        iolist_to_binary(
            format(#{level => alert, msg => {string, "derp"}, meta => #{time => 1}}, Config4)
        )
    ).

list_format_test() ->
    ErrorReport =
        #{
            level => error,
            meta => #{time => 1},
            msg => {report, #{report => [{hej, "hopp"}]}}
        },
    ?assertJSONEqual(
        <<"{\"level\":\"error\",\"report\":\"[{hej,\\\"hopp\\\"}]\",\"time\":1}">>,
        iolist_to_binary(format(ErrorReport, #{}))
    ).

meta_without_test() ->
    Error = #{
        level => info,
        msg => {report, #{answer => 42}},
        meta => #{secret => xyz}
    },
    ?assertEqual(
        #{
            <<"answer">> => 42,
            <<"level">> => <<"info">>,
            <<"secret">> => <<"xyz">>
        },
        json:decode(iolist_to_binary(format(Error, #{})))
    ),
    Config2 = #{meta_without => [secret]},
    ?assertEqual(
        #{
            <<"answer">> => 42,
            <<"level">> => <<"info">>
        },
        json:decode(iolist_to_binary(format(Error, Config2)))
    ),
    ok.

meta_with_test() ->
    Error = #{
        level => info,
        msg => {report, #{answer => 42}},
        meta => #{secret => xyz}
    },
    ?assertEqual(
        #{
            <<"answer">> => 42,
            <<"level">> => <<"info">>,
            <<"secret">> => <<"xyz">>
        },
        json:decode(iolist_to_binary(format(Error, #{})))
    ),
    Config2 = #{meta_with => [level]},
    ?assertEqual(
        #{
            <<"answer">> => 42,
            <<"level">> => <<"info">>
        },
        json:decode(iolist_to_binary(format(Error, Config2)))
    ),
    ok.

newline_test() ->
    ConfigDefault = #{new_line => true},
    ?assertEqual(
        <<"{\"level\":\"alert\",\"text\":\"derp\"}\n">>,
        iolist_to_binary(
            format(#{level => alert, msg => {string, "derp"}, meta => #{}}, ConfigDefault)
        )
    ),
    ConfigCRLF = #{
        new_line_type => crlf,
        new_line => true
    },
    ?assertEqual(
        <<"{\"level\":\"alert\",\"text\":\"derp\"}\r\n">>,
        iolist_to_binary(
            format(#{level => alert, msg => {string, "derp"}, meta => #{}}, ConfigCRLF)
        )
    ).

non_utf8_binary_test() ->
    ?assertJSONEqual(
        <<"{\"binary_non_utf8\":\"<<97,98,99,128>>\",\"level\":\"alert\"}">>,
        iolist_to_binary(
            format(
                #{
                    level => alert,
                    msg => {report, #{binary_non_utf8 => <<97, 98, 99, 128>>}},
                    meta => #{}
                },
                #{}
            )
        )
    ).

non_utf8_list_test() ->
    ?assertJSONEqual(
        <<"{\"list\":\"[1,2,128]\",\"level\":\"alert\"}">>,
        iolist_to_binary(
            format(
                #{
                    level => alert,
                    msg => {report, #{list => [1, 2, 128]}},
                    meta => #{}
                },
                #{}
            )
        )
    ).

%% what a crashed process could hold, and where it crashed
-define(SECRET, <<"Bearer secret">>).
-define(STACK, [{m, f, [?SECRET], [{file, "m.erl"}, {line, 7}]}]).
-define(REDACTED_STACK, "[{m,f,[<<\"...\">>],[{file,\"m.erl\"},{line,7}]}]").

decoded(Event, Config) ->
    json:decode(iolist_to_binary(format(Event, Config))).

otp_report() ->
    #{
        level => error,
        meta => #{},
        msg =>
            {report, #{
                label => {gen_server, terminate},
                state => #{token => ?SECRET},
                reason => {{badmatch, ?SECRET}, ?STACK}
            }}
    }.

emulator_message() ->
    #{
        level => error,
        meta => #{error_logger => #{emulator => true, tag => error}},
        msg => {"Error in process ~p with exit value:~n~p~n", [self(), {badmatch, ?SECRET}]}
    }.

error_logger_message(Format, Args) ->
    #{
        level => error,
        meta => #{},
        msg => {report, #{label => {error_logger, error_msg}, format => Format, args => Args}}
    }.

error_logger_report(Type, Report) ->
    #{
        level => error,
        meta => #{error_logger => #{tag => error_report, type => Type}},
        msg => {report, #{label => {error_logger, error_report}, report => Report}}
    }.

text(Event, Config) ->
    maps:get(<<"text">>, decoded(Event, Config)).

redact_otp_report_test() ->
    ?assertMatch(
        #{
            <<"state">> := #{<<"token">> := <<"...">>},
            <<"reason">> := <<"{{badmatch,<<\"...\">>}," ?REDACTED_STACK "}">>
        },
        decoded(otp_report(), #{})
    ),
    ?assertMatch(
        #{<<"state">> := #{<<"token">> := ?SECRET}},
        decoded(otp_report(), #{redact => false})
    ),
    ?assertEqual(nomatch, string:find(text(emulator_message(), #{}), ?SECRET)),
    ?assertNotEqual(nomatch, string:find(text(emulator_message(), #{redact => false}), ?SECRET)).

%% a term printed as it is gets redacted, a string that the caller chose to
%% print does not, also when both are in the same message
redact_error_logger_message_test() ->
    Crash = error_logger_message(
        "listener ~p had its request process exit with reason ~0p~n",
        [http, {{badmatch, ?SECRET}, ?STACK}]
    ),
    ?assertEqual(
        <<"listener http had its request process exit with reason {{badmatch,<<\"...\">>},",
            ?REDACTED_STACK, "}\n">>,
        text(Crash, #{})
    ),
    Connect = error_logger_message("Failed to connect to ~s:~p~n", ["kafka.example.net", 9094]),
    ?assertEqual(<<"Failed to connect to kafka.example.net:9094\n">>, text(Connect, #{})),
    Mixed = error_logger_message("~s exited with ~p", ["handler", {badmatch, ?SECRET}]),
    ?assertEqual(<<"handler exited with {badmatch,<<\"...\">>}">>, text(Mixed, #{})).

%% the report of a supervisor that is not OTP's own is redacted, a report that
%% the caller wrote is not
redact_error_logger_report_test() ->
    Supervisor = error_logger_report(supervisor_report, [
        {supervisor, {local, my_sup}},
        {reason, {badmatch, ?SECRET}},
        {offender, [{pid, self()}, {mfargs, {m, start_link, [?SECRET]}}]}
    ]),
    #{<<"report">> := Redacted} = decoded(Supervisor, #{}),
    ?assertEqual(nomatch, string:find(Redacted, ?SECRET)),
    ?assertNotEqual(nomatch, string:find(Redacted, <<"{reason,{badmatch,<<\"...\">>}}">>)),
    ?assertNotEqual(nomatch, string:find(Redacted, <<"{mfargs,{m,start_link,[<<\"...\">>]}}">>)),
    Own = error_logger_report(std_error, [{what, "it failed"}]),
    ?assertMatch(#{<<"report">> := <<"[{what,\"it failed\"}]">>}, decoded(Own, #{})).

redact_classes_test() ->
    Crash = error_logger_message("exit with reason ~p", [{badmatch, ?SECRET}]),
    Leaks = fun(Event, Config) ->
        string:find(iolist_to_binary(format(Event, Config)), ?SECRET) =/= nomatch
    end,
    [
        ?assertEqual(Expected, {
            Leaks(otp_report(), C), Leaks(emulator_message(), C), Leaks(Crash, C)
        })
     || {Redact, Expected} <- [
            {true, {false, false, false}},
            {[otp, error_logger], {false, false, false}},
            {[otp], {false, false, true}},
            {[error_logger], {true, true, false}},
            {[], {true, true, true}},
            {false, {true, true, true}}
        ],
        C <- [#{redact => Redact}]
    ].

%% the fun decides how a term is redacted, not where: a reason keeps its tag
%% and a stack trace its module, function, file and line
redact_fun_test() ->
    Config = #{
        redact_fun => fun
            (Term) when is_binary(Term); is_map(Term) -> redacted;
            (Term) -> Term
        end
    },
    ?assertMatch(
        #{
            <<"state">> := <<"redacted">>,
            <<"reason">> :=
                <<"{{badmatch,redacted},[{m,f,[redacted],[{file,\"m.erl\"},{line,7}]}]}">>
        },
        decoded(otp_report(), Config)
    ),
    Crash = error_logger_message("exit with reason ~p", [{badmatch, #{token => ?SECRET}}]),
    ?assertEqual(<<"exit with reason {badmatch,redacted}">>, text(Crash, Config)).

%% an event that cannot be redacted is replaced, since a formatter that
%% crashes makes the logger print the event as it is
unredactable_test() ->
    Crashing = #{redact_fun => fun(_) -> error(crash) end},
    ?assertEqual(
        #{
            <<"level">> => <<"error">>,
            <<"label">> => <<"{gen_server,terminate}">>,
            <<"text">> => ?UNREDACTABLE
        },
        decoded(otp_report(), Crashing)
    ),
    ?assertEqual(?UNREDACTABLE, text(emulator_message(), Crashing)),
    TooFewArgs = error_logger_message("~p and ~p", [?SECRET]),
    ?assertEqual(?UNREDACTABLE, text(TooFewArgs, #{})),
    ?assertError(_, format(TooFewArgs, #{redact => false})),
    %% metadata that cannot be formatted either
    BadTime = #{format_funs => #{time => fun(_) -> error(crash) end}},
    Event = otp_report(),
    ?assertEqual(
        #{<<"text">> => ?UNREDACTABLE},
        decoded(Event#{meta := #{time => 1}}, BadTime)
    ).
-endif.
