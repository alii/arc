%% A comparator that only subtracts a property of one of its arguments from the same one
%% of the other, or some of them in turn, tells what to sort by. Nothing could tell that
%% it isn't called, so each item is asked for its keys once instead.
-module(arc_interp_sort_ffi).
-export([sorted/3]).

-include("../rt/arc_rt_layout.hrl").
-include("../rt/arc_rt_arena.hrl").
-include("arc_interp_thread.hrl").

-define(AT(Pc), element(Pc + 1, Ops)).

%% the items in order, or none when the comparator has to be called
sorted(St, Cell, Items) ->
    case arc_interp_thread_calls_ffi:closure_in(Cell) of
        #s_closure{template = #func_template{arity = 2, length = 2, bytecode = Ops,
                                             is_class_constructor = false, is_async = false,
                                             is_generator = false}}
          when tuple_size(Ops) > 2 ->
            case keys(Ops, 0) of
                none -> ?NONE;
                [{[], Sign}] -> numbers(Items, Sign);
                [{Path, Sign}] -> by_one(St, Items, Path, Sign, []);
                Keys -> by_all(St, Items, Keys, [])
            end;
        _ -> ?NONE
    end.

%% a path from either argument and the sign of what it leads to for each difference, of
%% which a later one only counts when those before it are 0
keys(Ops, Pc) ->
    case operand(Ops, Pc) of
        {Place, Path, Pc1} ->
            case subtrahend(Ops, Pc1) of
                {Place1, Path, Pc2} when Place1 =/= Place ->
                    Key = {Path, 3 - 2 * Place},
                    case ?AT(Pc2) of
                        return -> [Key];
                        {jump_if_true_or_pop, Target} when ?AT(Target) =:= return ->
                            case ?AT(Pc2 + 1) of
                                {push_const, 0} when ?AT(Pc2 + 2) =:= return -> [Key];
                                _ ->
                                    case keys(Ops, Pc2 + 1) of
                                        none -> none;
                                        Keys -> [Key | Keys]
                                    end
                            end;
                        _ -> none
                    end;
                _ -> none
            end;
        none ->
            case ?AT(Pc) of
                {bin_op_local_local, sub, I, J} when I + J =:= 3, I * J =:= 2,
                                                     ?AT(Pc + 1) =:= return ->
                    [{[], 3 - 2 * I}];
                _ -> none
            end
    end.

operand(Ops, Pc) ->
    case ?AT(Pc) of
        {get_local_field, I, K} when I =:= 1; I =:= 2 -> path(Ops, Pc + 1, I, [{field, K}]);
        {get_local, I} when I =:= 1; I =:= 2 -> path(Ops, Pc + 1, I, []);
        _ -> none
    end.

path(Ops, Pc, I, Path) ->
    case ?AT(Pc) of
        {get_field, K} -> path(Ops, Pc + 1, I, [{field, K} | Path]);
        {push_const, N} when is_integer(N), N >= 0, ?AT(Pc + 1) =:= get_elem ->
            path(Ops, Pc + 2, I, [{elem, N} | Path]);
        _ -> {I, lists:reverse(Path), Pc}
    end.

subtrahend(Ops, Pc) ->
    case ?AT(Pc) of
        {bin_op_local_field, sub, I, K} when I =:= 1; I =:= 2 -> {I, [{field, K}], Pc + 1};
        _ ->
            case operand(Ops, Pc) of
                {I, Path, Pc1} when ?AT(Pc1) =:= {bin_op, sub} -> {I, Path, Pc1 + 1};
                _ -> none
            end
    end.

%% equal numbers are the same but for -0
numbers(Items, Sign) ->
    case lists:all(fun(N) -> ?IS_NUM(N) andalso N =/= -0.0 end, Items) of
        true when Sign =:= 1 -> {?SOME, lists:sort(Items)};
        true -> {?SOME, lists:reverse(lists:sort(Items))};
        false -> ?NONE
    end.

by_one(St, [Item | Items], Path, Sign, Pairs) ->
    case key(St, Item, Path) of
        N when ?IS_NUM(N) -> by_one(St, Items, Path, Sign, [{Sign * N, Item} | Pairs]);
        _ -> ?NONE
    end;
by_one(_, [], _, _, Pairs) -> in_order(Pairs).

by_all(St, [Item | Items], Keys, Pairs) ->
    case keys_of(St, Item, Keys) of
        none -> ?NONE;
        Of -> by_all(St, Items, Keys, [{Of, Item} | Pairs])
    end;
by_all(_, [], _, Pairs) -> in_order(Pairs).

keys_of(St, Item, [{Path, Sign} | Keys]) ->
    case key(St, Item, Path) of
        N when ?IS_NUM(N) ->
            case keys_of(St, Item, Keys) of
                none -> none;
                Of -> [Sign * N | Of]
            end;
        _ -> none
    end;
keys_of(_, _, []) -> [].

in_order(Pairs) ->
    {?SOME, [Item || {_, Item} <- lists:keysort(1, lists:reverse(Pairs))]}.

%% what a path leads to, or miss when finding it runs any code
key(St, V, [{field, K} | Path]) -> key(St, arc_interp_prop_ffi:get_field(St, V, K), Path);
key(St, V, [{elem, N} | Path]) -> key(St, arc_interp_prop_ffi:get_elem(St, V, N), Path);
key(_, V, []) -> V.
