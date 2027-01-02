%% The compiler turns `|| K := V <- Map` into calls of this module, which AtomVM doesn't
%% have. They go by {K, V, Next}, and none at the end
-module(erts_internal).
-export([mc_iterator/1, mc_refill/1]).

mc_iterator(Map) when is_map(Map) ->
    lists:foldr(fun({K, V}, Next) -> {K, V, Next} end, none, maps:to_list(Map));
mc_iterator(_) -> [].

%% for the rest of a large map, all of which is in the first answer here
mc_refill([_ | _]) -> none.
