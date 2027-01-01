%% offsets here are local minus utc; the parser negates the posix sign
-module(arc_posix_tz).

-export([parse/1, offset_at/2, transitions/3, year_of/1]).

-export_type([posix_tz/0]).

-define(SECONDS_PER_DAY, 86400).

%% posix Mm.w.d, Jn and n date rules
-type rule() :: {m, 1..12, 1..5, 0..6, integer()}
              | {j, 1..365, integer()}
              | {d0, 0..365, integer()}.

-type posix_tz() :: {fixed, integer()}
                  | {dst, integer(), integer(), rule(), rule()}.

-spec parse(string()) -> posix_tz() | none.
parse(S) ->
    maybe
        {ok, R1} ?= parse_name(S),
        {ok, StdPosix, R2} ?= parse_signed_hms(R1),
        parse_dst(-StdPosix, R2)
    else
        none -> none
    end.

parse_dst(StdOff, S) ->
    case parse_name(S) of
        none -> {fixed, StdOff};
        {ok, R3} ->
            {DstOff, R4} =
                case parse_signed_hms(R3) of
                    {ok, DstPosix, RR} -> {-DstPosix, RR};
                    none -> {StdOff + 3600, R3}
                end,
            parse_dst_rules(StdOff, DstOff, R4)
    end.

parse_dst_rules(StdOff, DstOff, "," ++ R5) ->
    maybe
        {ok, DstStart, "," ++ R6} ?= parse_rule(R5),
        {ok, DstEnd, _} ?= parse_rule(R6),
        {dst, StdOff, DstOff, DstStart, DstEnd}
    else
        _ -> {fixed, StdOff}
    end;
parse_dst_rules(StdOff, DstOff, _) ->
    %% with no rule given, posix uses its default us rule
    {dst, StdOff, DstOff, {m, 3, 2, 0, 7200}, {m, 11, 1, 0, 7200}}.

parse_name("<" ++ Rest) ->
    case lists:splitwith(fun(C) -> C =/= $> end, Rest) of
        {Q, ">" ++ R} when Q =/= [] -> {ok, R};
        _ -> none
    end;
parse_name(S) ->
    {Name, R} = lists:splitwith(fun is_alpha/1, S),
    case Name of
        [] -> none;
        _ -> {ok, R}
    end.

is_alpha(C) -> (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z).

%% [+-]h[:m[:s]] in seconds
parse_signed_hms(S) ->
    {Sign, R0} = case S of
        "-" ++ R -> {-1, R};
        "+" ++ R -> {1, R};
        _ -> {1, S}
    end,
    case parse_int(R0) of
        {ok, H, R1} ->
            {M, R2} = parse_opt_colon_int(R1),
            {Sec, R3} = parse_opt_colon_int(R2),
            {ok, Sign * (H * 3600 + M * 60 + Sec), R3};
        none -> none
    end.

parse_opt_colon_int(":" ++ R) ->
    case parse_int(R) of
        {ok, N, R2} -> {N, R2};
        none -> {0, ":" ++ R}
    end;
parse_opt_colon_int(R) -> {0, R}.

parse_int(S) ->
    {Digits, R} = lists:splitwith(fun(C) -> C >= $0 andalso C =< $9 end, S),
    case Digits of
        [] -> none;
        _ -> {ok, list_to_integer(Digits), R}
    end.

%% the parser checks ranges, so evaluation has no error handling
in_range(N, Lo, Hi) -> N >= Lo andalso N =< Hi.

parse_rule("M" ++ R0) ->
    maybe
        {ok, M, "." ++ R1} ?= parse_int(R0),
        {ok, W, "." ++ R2} ?= parse_int(R1),
        {ok, D, R3} ?= parse_int(R2),
        {T, R4} = parse_rule_time(R3),
        nth_weekday_rule(M, W, D, T, R4)
    else
        _ -> none
    end;
parse_rule("J" ++ R0) ->
    maybe
        {ok, N, R1} ?= parse_int(R0),
        {T, R2} = parse_rule_time(R1),
        true ?= in_range(N, 1, 365),
        {ok, {j, N, T}, R2}
    else
        _ -> none
    end;
parse_rule(S) ->
    maybe
        {ok, N, R1} ?= parse_int(S),
        {T, R2} = parse_rule_time(R1),
        true ?= in_range(N, 0, 365),
        {ok, {d0, N, T}, R2}
    else
        _ -> none
    end.

%% week 5 = last, weekday 0 = sunday
nth_weekday_rule(M, W, D, T, Rest) ->
    case in_range(M, 1, 12) andalso in_range(W, 1, 5) andalso in_range(D, 0, 6) of
        true -> {ok, {m, M, W, D, T}, Rest};
        false -> none
    end.

parse_rule_time("/" ++ R0) ->
    case parse_signed_hms(R0) of
        {ok, T, R} -> {T, R};
        none -> {7200, R0}
    end;
parse_rule_time(R) -> {7200, R}.

-spec offset_at(posix_tz(), integer()) -> integer().
offset_at({fixed, Off}, _Sec) -> Off;
offset_at(Tz, Sec) ->
    %% a rule's hours and the offset can bring a change forward a week
    offset_at(Tz, Sec, year_of(Sec + 8 * ?SECONDS_PER_DAY)).

%% from the last change up to Sec, in this year or an earlier one
offset_at({dst, Std, Dst, DstStart, DstEnd} = Tz, Sec, Y) ->
    case {rule_to_utc(Y, DstStart, Std), rule_to_utc(Y, DstEnd, Dst)} of
        {Start, End} when Start =< Sec, (End > Sec orelse End < Start) -> Dst;
        {_, End} when End =< Sec -> Std;
        _ -> offset_at(Tz, Sec, Y - 1)
    end.

-spec transitions(posix_tz(), integer(), integer()) -> [{integer(), integer()}].
transitions({fixed, _Off}, _FromY, _ToY) -> [];
transitions({dst, Std, Dst, DstStart, DstEnd}, FromY, ToY) ->
    L = lists:flatmap(
          fun(Y) ->
              [{rule_to_utc(Y, DstStart, Std), Dst},
               {rule_to_utc(Y, DstEnd, Dst), Std}]
          end, lists:seq(FromY, ToY)),
    lists:keysort(1, L).

rule_to_utc(Y, Rule, OffBefore) ->
    {Day, Time} = day_and_time(Y, Rule),
    Day * ?SECONDS_PER_DAY + Time - OffBefore.

day_and_time(Y, {m, M, W, D, T}) ->
    First = epoch_day(Y, M, 1),
    Weekday = 'arc@internal@gregorian':weekday_from_days(First),
    Day = First + (D - Weekday + 7) rem 7 + (W - 1) * 7,
    case W =:= 5 andalso Day - First >= 'arc@internal@gregorian':days_in_month(Y, M) of
        true -> {Day - 7, T};
        false -> {Day, T}
    end;
day_and_time(Y, {j, N, T}) when N > 59 ->
    %% Jn never counts feb 29
    {epoch_day(Y, 3, 1) + N - 60, T};
day_and_time(Y, {j, N, T}) -> {epoch_day(Y, 1, 1) + N - 1, T};
day_and_time(Y, {d0, N, T}) -> {epoch_day(Y, 1, 1) + N, T}.

epoch_day(Y, M, D) -> 'arc@internal@gregorian':days_from_civil(Y, M, D).

-spec year_of(integer()) -> integer().
year_of(Sec) ->
    Day = 'arc@internal@int_math':floor_div(Sec, ?SECONDS_PER_DAY),
    element(2, 'arc@internal@gregorian':civil_from_days(Day)).
