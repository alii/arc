%% sorts by the vm's own order of terms
-module(arc_rt_sorting_ffi).
-export([strings/1, numbers/1, by_text/1]).

-include("../arc_rt_layout.hrl").

strings(Items) ->
    case lists:all(fun is_binary/1, Items) of
        true -> {?SOME, lists:sort(Items)};
        false -> ?NONE
    end.

%% the vm takes -0.0 and 0.0 for equal
numbers(Items) ->
    case lists:all(fun(N) -> is_number(N) andalso N =/= -0.0 end, Items) of
        true -> {?SOME, lists:sort(Items)};
        false -> ?NONE
    end.

by_text(Pairs) -> [Value || {_, Value} <- lists:keysort(1, Pairs)].
