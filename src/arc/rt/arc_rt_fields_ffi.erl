%% several named fields of an object at once, for a caller that knows that reading
%% them runs no code
-module(arc_rt_fields_ffi).
-export([of_shaped/3, of_props/2, lacks/3]).

-include("arc_rt_layout.hrl").

of_shaped([K | Keys], Offs, Slots) ->
    Field = case Offs of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> {?SOME, ?SLOT_AT(Slots, Off)};
        _ -> ?NONE
    end,
    [Field | of_shaped(Keys, Offs, Slots)];
of_shaped([], _, _) -> [].

%% none if there is a getter among them, or another name took a key's place
of_props(Keys, Props) -> of_props(Keys, Props, []).

of_props([K | Keys], Props, Found) ->
    case Props of
        #{?KEY_ID(K) := [V | _]} -> of_props(Keys, Props, [{?SOME, V} | Found]);
        #{?KEY_ID(K) := {Text, V, _}} when ?IS_TEXT_OF(Text, K) ->
            of_props(Keys, Props, [{?SOME, V} | Found]);
        #{?KEY_ID(K) := _} -> ?NONE;
        _ -> of_props(Keys, Props, [?NONE | Found])
    end;
of_props([], _, Found) -> {?SOME, lists:reverse(Found)}.

%% whether an object has none of the keys whose field is missing. Its offsets and
%% its props both have a name under its id, or another one that took the place, for
%% which the answer is no
lacks(Map, [K | Keys], [?NONE | Fields]) ->
    not is_map_key(?KEY_ID(K), Map) andalso lacks(Map, Keys, Fields);
lacks(Map, [_ | Keys], [_ | Fields]) -> lacks(Map, Keys, Fields);
lacks(_, [], []) -> true.
