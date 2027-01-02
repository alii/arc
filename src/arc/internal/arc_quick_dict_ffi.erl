%% matching on a map looks a key up in place, where maps:find is a call
-module(arc_quick_dict_ffi).
-export([get/2, has_key/2]).

get(Dict, Key) ->
    case Dict of
        #{Key := Value} -> {ok, Value};
        _ -> {error, nil}
    end.

has_key(Dict, Key) ->
    case Dict of
        #{Key := _} -> true;
        _ -> false
    end.
