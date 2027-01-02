-module(arc_rt_intl_memo_ffi).
-export([plain_slots/2]).

plain_slots(Slots, MaxText) ->
    Values = tuple_to_list(Slots),
    case lists:all(fun(V) -> plain(V, MaxText) end, Values) of
        true -> {some, list_to_tuple([own(V) || V <- Values])};
        false -> none
    end.

plain(V, MaxText) when is_binary(V) -> byte_size(V) =< MaxText;
plain(V, _) ->
    is_number(V) orelse is_boolean(V) orelse V =:= undefined orelse V =:= null.

own(V) when is_binary(V) -> binary:copy(V);
own(V) -> V.
