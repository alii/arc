%% every offset here is local minus utc in seconds. This module does no io;
%% arc_zoneinfo_ffi does that
-module(arc_time_zone_ffi).

-export([known_identifier/1, canonical_id/1, rules_offset_at/2, rules_next_transition/2,
         rules_previous_transition/2, utc_time_zone/0, tzif_zone/2,
         posix_zone/1, time_zone_id/1, zone_offset_at_utc_ms/2,
         zone_offset_at_local_ms/2]).

-export_type([local_zone/0]).

-compile({inline, [floor_div/2, to_minutes/1, zone_offset/2, steady_offset/3]}).

-type local_zone() :: {tzif, binary(), arc_tzif:tz()}
                    | {posix, arc_posix_tz:posix_tz()}
                    | none.

-spec known_identifier(binary()) -> {some, binary()} | none.
known_identifier(Id) when is_binary(Id) ->
    case maps:find(ascii_lowercase(Id), arc_tz_links_ffi:names_by_lowercase()) of
        {ok, Proper} -> {some, Proper};
        error -> none
    end.

ascii_lowercase(Bin) -> << <<(ascii_lower(C))>> || <<C>> <= Bin >>.

ascii_lower(C) when C >= $A, C =< $Z -> C + 32;
ascii_lower(C) -> C.

-spec canonical_id(binary()) -> binary().
canonical_id(Id) when is_binary(Id) ->
    Proper = case known_identifier(Id) of
        {some, P} -> P;
        none -> Id
    end,
    maps:get(Proper, arc_tz_links_ffi:links(), Proper).

-spec rules_offset_at(arc_tzif:tz(), integer()) -> integer().
rules_offset_at(Rules, Sec) -> arc_tzif:offset_at(Rules, Sec).

-spec rules_next_transition(arc_tzif:tz(), integer()) -> {some, integer()} | none.
rules_next_transition(Rules, Sec) ->
    arc_tzif:next_transition(Rules, Sec).

-spec rules_previous_transition(arc_tzif:tz(), integer()) -> {some, integer()} | none.
rules_previous_transition(Rules, Sec) ->
    arc_tzif:previous_transition(Rules, Sec).

-spec utc_time_zone() -> local_zone().
utc_time_zone() -> none.

-spec tzif_zone(binary(), arc_tzif:tz()) -> local_zone().
tzif_zone(Id, Rules) -> {tzif, Id, Rules}.

%% a posix tz rule string such as "EST5EDT,M3.2.0,M11.1.0"
-spec posix_zone(binary()) -> {some, local_zone()} | none.
posix_zone(Tz) when is_binary(Tz) ->
    case arc_posix_tz:parse(binary_to_list(Tz)) of
        none -> none;
        PosixTz -> {some, {posix, PosixTz}}
    end.

-spec time_zone_id(local_zone()) -> {some, binary()} | none.
time_zone_id({tzif, Id, _Tz}) -> {some, Id};
time_zone_id(_PosixOrNone) -> none.

-spec zone_offset_at_utc_ms(local_zone(), integer()) -> integer().
zone_offset_at_utc_ms(none, _EpochMs) -> 0;
zone_offset_at_utc_ms(Zone, EpochMs) when is_integer(EpochMs) ->
    to_minutes(zone_offset(Zone, floor_div(EpochMs, 1000))).

%% §21.4.1.25 localtza, isUTC false
-spec zone_offset_at_local_ms(local_zone(), integer()) -> integer().
zone_offset_at_local_ms(none, _LocalMs) -> 0;
zone_offset_at_local_ms(Zone, LocalMs) when is_integer(LocalMs) ->
    LocalSec = floor_div(LocalMs, 1000),
    to_minutes(case steady_offset(Zone, LocalSec - 86400, LocalSec + 86400) of
        none ->
            Before = zone_offset(Zone, LocalSec - 86400),
            case zone_offset(Zone, LocalSec + 86400) of
                Before -> Before;
                After -> local_offset(Zone, LocalSec, Before, After)
            end;
        Offset -> Offset
    end).

%% the one offset from From to To, or none if it may change in between
steady_offset({posix, _}, _, _) -> none;
steady_offset({tzif, _Id, Tz}, From, To) -> arc_tzif:steady_offset(Tz, From, To).

%% ambiguous or skipped wall times use the earlier offset
local_offset(Zone, LocalSec, Before, After) ->
    case zone_offset(Zone, LocalSec - Before) =:= Before of
        true -> Before;
        false ->
            case zone_offset(Zone, LocalSec - After) =:= After of
                true -> After;
                false -> Before
            end
    end.

zone_offset({posix, PosixTz}, Sec) -> arc_posix_tz:offset_at(PosixTz, Sec);
zone_offset({tzif, _Id, Tz}, Sec) -> arc_tzif:offset_at(Tz, Sec).

to_minutes(OffSec) -> floor_div(OffSec, 60).

%% same as int_math.floor_div
floor_div(A, B) ->
    case A rem B =/= 0 andalso (A < 0) =/= (B < 0) of
        true -> A div B - 1;
        false -> A div B
    end.
