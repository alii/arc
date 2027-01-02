%% A comparator that looks at the same part of both of its arguments, or at some parts in
%% turn, tells what to sort by. Nothing could tell that it isn't called, so its code is
%% followed here once for each way that two such parts can compare, and then each item is
%% asked for its parts once.
-module(arc_interp_sort_ffi).
-export([sorted/3, by/3, numbers_by/3]).

-include("../rt/arc_rt_layout.hrl").
-include("../rt/arc_rt_arena.hrl").
-include("arc_interp_thread.hrl").

-define(NAMED(Name), {?KEY_NAMED, _, Name}).
%% following a comparator further costs more than it can save
-define(MAX_OPS, 120).
-define(MAX_PARTS, 4).

%% On the stack is a part of an argument, {part, 1 or 2, steps to it, last one first}, a
%% value, {is, V}, or a number of which only the sign is known, {sign, -1, 0 or 1}.
%% What depends on how the two parts compare is {order, Part, if less, if equal, if
%% greater} until something looks at it. known has the parts that are settled by then.
%% reads and compared are the parts that were looked at, which could have thrown or run
%% code, and so each item is asked for all of them
-record(run, {st, ops, env, slots, known = [], reads = [], compared = []}).

%% the items in order, or none when the comparator has to be called
sorted(St, Cell, Items) ->
    case arc_interp_thread_calls_ffi:closure_in(Cell) of
        #s_closure{} = Closure -> by(St, Closure, Items);
        _ -> ?NONE
    end.

by(St, #s_closure{env = Env} = Closure, Items) ->
    case ops_of(Closure) of
        {Ops, First} -> by_ops(St, Ops, Env, First, Items);
        none -> ?NONE
    end.

%% the tree array in order, or false unless it has only numbers and the comparator puts
%% them in their own order, either way around
numbers_by(St, #s_closure{env = Env} = Closure, Items) ->
    case ops_of(Closure) of
        {{{bin_op_local_local, sub, I, J}, return}, First} when I + J =:= First + First + 1 ->
            arc_rt_number_sort_ffi:in_order(Items, J - I);
        {Ops, First} ->
            case followed(St, Ops, Env, First) of
                {[{[], Sign}], _, _} -> arc_rt_number_sort_ffi:in_order(Items, Sign);
                _ -> false
            end;
        none -> false
    end.

%% what it runs and the slot of its first argument
ops_of(#s_closure{template = #func_template{arity = 2, length = 2,
                                            is_class_constructor = false, is_async = false,
                                            is_generator = false} = Template}) ->
    #func_template{bytecode = Ops} = arc_rt_packed_code_ffi:unpacked(Template),
    case arc_bytecode_ops_ffi:count(Ops) < ?MAX_OPS
         andalso arc_interp_thread_calls_ffi:laid_out(Template) of
        {nothing, N} -> {arc_bytecode_ops_ffi:to_tuple(Ops), N + 1};
        {this, N} -> {arc_bytecode_ops_ffi:to_tuple(Ops), N + 2};
        _ -> none
    end;
ops_of(_) -> none.

%% most are (a, b) => a - b or (a, b) => a.name - b.name. Following any other costs about
%% as much as the calls for five items
by_ops(St, {{bin_op_local_local, sub, I, J}, return}, _, First, Items)
  when I + J =:= First + First + 1 ->
    case numbers(Items, J - I) of
        ?NONE -> by_keys(St, Items, [{number, [], J - I}], 1, false);
        Sorted -> Sorted
    end;
by_ops(St, {{get_local_field, I, K}, {bin_op_local_field, sub, J, K}, return}, _, First, Items)
  when I + J =:= First + First + 1 ->
    by_keys(St, Items, [{number, [{field, K}], J - I}], 1, false);
by_ops(St, Ops, Env, First, [_, _, _, _, _, _ | _] = Items) ->
    case followed(St, Ops, Env, First) of
        none -> ?NONE;
        {Parts, Later, Compared} -> by_parts(St, Items, Parts, Later, Compared)
    end;
by_ops(_, _, _, _, _) -> ?NONE.

followed(St, Ops, Env, First) ->
    Slots = [{First, {part, 1, []}}, {First + 1, {part, 2, []}}],
    case parts(follow(1, [], #run{st = St, ops = Ops, env = Env, slots = Slots}), []) of
        none -> none;
        {Parts, Later, Reads, Compared} ->
            case all_are_in(Parts, Reads, Compared) of
                true -> {Parts, Later, Compared};
                false -> none
            end
    end.

%% {ends, whether the first argument comes first, reads, compared} or {split, Part, what
%% it is for less, equal and greater}
follow(Pc, Stack, #run{ops = Ops, slots = Slots} = Run) ->
    case {element(Pc, Ops), Stack} of
        {return, [V | _]} ->
            case settled(V, Run) of
                {order, Part, _, _, _} -> split(Part, Pc, Stack, Run);
                {sign, S} -> {ends, S < 0, Run#run.reads, Run#run.compared};
                {is, N} when ?IS_NUM(N) -> {ends, N < 0, Run#run.reads, Run#run.compared};
                {is, W} when is_boolean(W); ?IS_NULLISH(W) ->
                    {ends, false, Run#run.reads, Run#run.compared};
                _ -> none
            end;
        {{get_local, I}, _} -> push(slot(I, Run), Pc, Stack, Run);
        {{get_env, I}, _} -> push({is, element(I, element(1, Run#run.env))}, Pc, Stack, Run);
        {{push_const, V}, _} -> push({is, V}, Pc, Stack, Run);
        {{put_local, I}, [V | Below]} ->
            follow(Pc + 1, Below, Run#run{slots = lists:keystore(I, 1, Slots, {I, V})});
        {dup, [V | _]} -> push(V, Pc, Stack, Run);
        {pop, [_ | Below]} -> follow(Pc + 1, Below, Run);
        {require_object_coercible, [V | Below]} -> push(step(V, object), Pc, Below, Run);
        {{unpack_array, N, _}, [V | Below]} ->
            case step(V, {unpack, N}) of
                {part, Of, Steps} ->
                    Values = [{part, Of, [{nth, I} | Steps]} || I <- lists:seq(1, N)],
                    follow(Pc + 1, Values ++ Below, Run#run{reads = [Steps | Run#run.reads]});
                none -> none
            end;
        {{get_field, K}, [V | Below]} -> push(step(V, {field, K}), Pc, Below, Run);
        {{get_local_field, I, K}, _} -> push(step(slot(I, Run), {field, K}), Pc, Stack, Run);
        {get_elem, [K, V | Below]} -> push(elem(V, K), Pc, Below, Run);
        {{get_elem_locals, I, J}, _} -> push(elem(slot(I, Run), slot(J, Run)), Pc, Stack, Run);
        {{get_field_call, K}, [V | Below]} -> push(called(V, K, Run), Pc, Below, Run);
        {{get_local_field_call, I, K}, _} -> push(called(slot(I, Run), K, Run), Pc, Stack, Run);
        {{get_field_keep, K}, _} -> push(method(K, Run), Pc, Stack, Run);
        {{get_field_call1, K, I}, [V | Below]} ->
            put_in_order(method(K, Run), V, slot(I, Run), Pc, Below, Run);
        {{call_method, 1}, [Y, Method, X | Below]} ->
            put_in_order(Method, X, Y, Pc, Below, Run);
        {{bin_op, Op}, [Y, X | Below]} -> binary(Op, X, Y, Pc, Stack, Below, Run);
        {{bin_op_const, Op, V}, [X | Below]} -> binary(Op, X, {is, V}, Pc, Stack, Below, Run);
        {{bin_op_local, Op, I}, [X | Below]} ->
            binary(Op, X, slot(I, Run), Pc, Stack, Below, Run);
        {{bin_op_local_field, Op, I, K}, [X | Below]} ->
            binary(Op, X, step(slot(I, Run), {field, K}), Pc, Stack, Below, Run);
        {{bin_op_local_local, Op, I, J}, _} ->
            binary(Op, slot(I, Run), slot(J, Run), Pc, Stack, Stack, Run);
        {{bin_op_local_const, Op, I, V}, _} ->
            binary(Op, slot(I, Run), {is, V}, Pc, Stack, Stack, Run);
        {{unary_op, neg}, [V | Below]} ->
            case settled(V, Run) of
                {order, Part, _, _, _} -> split(Part, Pc, Stack, Run);
                X -> push(times({is, -1}, X), Pc, Below, Run)
            end;
        {{jump, To}, _} -> jump(To, Pc, Stack, Run);
        {{jump_if_false, To}, [V | Below]} ->
            test(V, {Pc + 1, Below}, {To, Below}, Pc, Stack, Run);
        {{jump_if_true, To}, [V | Below]} ->
            test(V, {To, Below}, {Pc + 1, Below}, Pc, Stack, Run);
        {{jump_if_false_or_pop, To}, [V | Below]} ->
            test(V, {Pc + 1, Below}, {To, Stack}, Pc, Stack, Run);
        {{jump_if_true_or_pop, To}, [V | Below]} ->
            test(V, {To, Stack}, {Pc + 1, Below}, Pc, Stack, Run);
        {{jump_if_local, I, Yes, No}, _} ->
            test(slot(I, Run), {Yes, Stack}, {No, Stack}, Pc, Stack, Run);
        {{cmp_jump, Op, Yes, No}, [Y, X | Below]} ->
            compare(Op, X, Y, {Yes, Below}, {No, Below}, Pc, Stack, Run);
        {{cmp_const_jump, V, Op, Yes, No}, [X | Below]} ->
            compare(Op, X, {is, V}, {Yes, Below}, {No, Below}, Pc, Stack, Run);
        {{cmp_local_local_jump, I, J, Op, Yes, No}, _} ->
            compare(Op, slot(I, Run), slot(J, Run), {Yes, Stack}, {No, Stack}, Pc, Stack, Run);
        {{cmp_local_const_jump, I, V, Op, Yes, No}, _} ->
            compare(Op, slot(I, Run), {is, V}, {Yes, Stack}, {No, Stack}, Pc, Stack, Run);
        _ -> none
    end.

push(none, _, _, _) -> none;
push({part, _, [_ | _] = Steps} = V, Pc, Stack, #run{reads = Reads} = Run) ->
    follow(Pc + 1, [V | Stack], Run#run{reads = [Steps | Reads]});
push(V, Pc, Stack, Run) -> follow(Pc + 1, [V | Stack], Run).

%% back is where a loop goes
jump(To, Pc, Stack, Run) when To > Pc -> follow(To, Stack, Run);
jump(_, _, _, _) -> none.

slot(I, #run{slots = Slots, env = Env}) ->
    case lists:keyfind(I, 1, Slots) of
        {_, V} -> V;
        false when I =< tuple_size(Env) -> {is, element(I, Env)};
        false -> none
    end.

step({part, Of, Steps}, Step) -> {part, Of, [Step | Steps]};
step(_, _) -> none.

elem(V, {is, K}) when ?IS_INT(K), K >= 0; ?IS_STR(K) -> step(V, {elem, K});
elem(_, _) -> none.

%% a method of strings that no script has replaced
called(V, ?NAMED(Name) = K, Run) when Name =:= <<"toLowerCase">>; Name =:= <<"toUpperCase">> ->
    case native(K, Run) of
        {_, string_prototype_to_lower_case} -> step(V, lower);
        {_, string_prototype_to_upper_case} -> step(V, upper);
        _ -> none
    end;
called(_, _, _) -> none.

method(?NAMED(<<"localeCompare">>) = K, Run) ->
    case native(K, Run) of
        {intl_host_override, string_locale_compare} -> locale_compare;
        _ -> none
    end;
method(_, _) -> none.

native(K, #run{st = St}) ->
    case arc_interp_prop_ffi:get_field(St, <<>>, K) of
        Fn when ?IS_HANDLE(Fn) ->
            case arc_rt_store_ffi:callee_get(St, Fn) of
                {?SOBJECT_TAG, {?NATIVEFN_TAG, Token, _, _, _, _}, _, _, _, _} ->
                    case Token of
                        {_, {_, _} = Which} -> Which;
                        _ -> Token
                    end;
                _ -> none
            end;
        _ -> none
    end.

put_in_order(locale_compare, {part, Of, Steps}, {part, Other, Steps}, Pc, Below, Run)
  when Of =/= Other ->
    Part = [by_locale | Steps],
    V = order(Of, Part, {sign, -1}, {sign, 0}, {sign, 1}),
    push(V, Pc, Below, Run#run{compared = [{Part, as_text} | Run#run.compared]});
put_in_order(_, _, _, _, _, _) -> none.

binary(Op, X, Y, Pc, Stack, Below, Run) ->
    case relation(Op, X, Y, Run) of
        {order, Part, _, _, _} = Looked when Looked =:= X; Looked =:= Y ->
            split(Part, Pc, Stack, Run);
        {order, Part, _, _, _} = V ->
            push(V, Pc, Below, Run#run{compared = [{Part, Op} | Run#run.compared]});
        V -> push(V, Pc, Below, Run)
    end.

compare(Op, X, Y, Yes, No, Pc, Stack, Run) ->
    case relation(Op, X, Y, Run) of
        none -> none;
        V -> test(V, Yes, No, Pc, Stack, Run)
    end.

test(V, {Yes, IfTrue}, {No, IfFalse}, Pc, Stack, Run) ->
    case settled(V, Run) of
        {order, Part, _, _, _} -> split(Part, Pc, Stack, Run);
        {sign, 0} -> jump(No, Pc, IfFalse, Run);
        {sign, _} -> jump(Yes, Pc, IfTrue, Run);
        {is, N} when N == 0; N =:= false; ?IS_NULLISH(N) -> jump(No, Pc, IfFalse, Run);
        {is, N} when ?IS_NUM(N); N =:= true -> jump(Yes, Pc, IfTrue, Run);
        _ -> none
    end.

%% what Op makes of X and Y, or the one of them that has to be settled first
relation(Op, {part, Of, Part}, {part, Other, Part}, _) when Of =/= Other ->
    case Op of
        sub -> order(Of, Part, {sign, -1}, {sign, 0}, {sign, 1});
        less -> order(Of, Part, {is, true}, {is, false}, {is, false});
        less_eq -> order(Of, Part, {is, true}, {is, true}, {is, false});
        greater -> order(Of, Part, {is, false}, {is, false}, {is, true});
        greater_eq -> order(Of, Part, {is, false}, {is, true}, {is, true});
        _ when Op =:= strict_eq; Op =:= loose_eq ->
            order(Of, Part, {is, false}, {is, true}, {is, false});
        _ when Op =:= strict_not_eq; Op =:= loose_not_eq ->
            order(Of, Part, {is, true}, {is, false}, {is, true});
        _ -> none
    end;
relation(Op, X, Y, Run) ->
    case {settled(X, Run), settled(Y, Run)} of
        {{order, _, _, _, _}, _} -> X;
        {_, {order, _, _, _, _}} -> Y;
        {A, B} when Op =:= mul -> times(A, B);
        {{sign, S}, {is, 0}} -> {is, signed(Op, S)};
        {{is, A}, {is, B}} when Op =:= sub, is_boolean(A), is_boolean(B) ->
            {is, number(A) - number(B)};
        _ -> none
    end.

signed(less, S) -> S < 0;
signed(less_eq, S) -> S =< 0;
signed(greater, S) -> S > 0;
signed(greater_eq, S) -> S >= 0;
signed(Op, S) when Op =:= strict_eq; Op =:= loose_eq -> S =:= 0;
signed(Op, S) when Op =:= strict_not_eq; Op =:= loose_not_eq -> S =/= 0;
signed(_, _) -> unknown.

number(true) -> 1;
number(false) -> 0.

times({is, N}, {sign, S}) when ?IS_NUM(N), N > 0 -> {sign, S};
times({is, N}, {sign, S}) when ?IS_NUM(N), N < 0 -> {sign, -S};
times({sign, _} = S, {is, _} = N) -> times(N, S);
times({is, A}, {is, B}) when ?IS_INT(A), ?IS_INT(B), abs(A) < 1000, abs(B) < 1000 -> {is, A * B};
times(_, _) -> none.

%% as the first argument's part compares with the second's
order(1, Part, Less, Equal, Greater) -> {order, Part, Less, Equal, Greater};
order(2, Part, Less, Equal, Greater) -> {order, Part, Greater, Equal, Less}.

settled({order, Part, _, _, _} = Order, #run{known = Known}) ->
    case lists:keyfind(Part, 1, Known) of
        {_, At} -> element(At, Order);
        false -> Order
    end;
settled(V, _) -> V.

split(Part, Pc, Stack, #run{known = Known} = Run) when length(Known) < ?MAX_PARTS ->
    case follow(Pc, Stack, Run#run{known = [{Part, 3} | Known]}) of
        none -> none;
        Less ->
            case follow(Pc, Stack, Run#run{known = [{Part, 5} | Known]}) of
                none -> none;
                Greater ->
                    case follow(Pc, Stack, Run#run{known = [{Part, 4} | Known]}) of
                        none -> none;
                        Equal -> {split, Part, Less, Equal, Greater}
                    end
            end
    end;
split(_, _, _, _) -> none.

%% the parts to sort by, each with the sign of its order, whether the later of two equal
%% items comes first, and all that was read and compared. The comparator is asked whether
%% a later item comes before an earlier one
parts({split, Part, {ends, First, R1, C1}, Equal, {ends, Last, R2, C2}}, Parts)
  when First =/= Last ->
    Sign = case First of
        true -> 1;
        false -> -1
    end,
    case parts(Equal, [{Part, Sign} | Parts]) of
        none -> none;
        {All, Later, Reads, Compared} -> {All, Later, R1 ++ R2 ++ Reads, C1 ++ C2 ++ Compared}
    end;
parts({ends, Later, Reads, Compared}, Parts) -> {lists:reverse(Parts), Later, Reads, Compared};
parts(_, _) -> none.

all_are_in(Parts, Reads, Compared) ->
    lists:all(fun({Part, _}) -> lists:keymember(Part, 1, Parts) end, Compared)
        andalso lists:all(fun(Read) ->
                              lists:any(fun({Part, _}) -> lists:suffix(Read, Part) end, Parts)
                          end, Reads).

by_parts(_, Items, [], true, _) -> {?SOME, lists:reverse(Items)};
by_parts(_, Items, [], false, _) -> {?SOME, Items};
by_parts(St, [Item | _] = Items, Parts, Later, Compared) ->
    Keys = [{key_kind(St, Item, Part, Compared), lists:reverse(Part), Sign}
            || {Part, Sign} <- Parts],
    %% numbers can change their sign, text can't
    Texts = [Sign || {Kind, _, Sign} <- Keys, Kind =/= number],
    case lists:usort(Texts) of
        [] when tl(Keys) =:= [], element(2, hd(Keys)) =:= [] -> numbers(Items, element(3, hd(Keys)));
        [] -> by_keys(St, Items, Keys, 1, Later);
        [Sign] -> by_keys(St, Items, Keys, Sign, Later);
        _ -> ?NONE
    end.

key_kind(_, _, [by_locale | _], _) -> letters;
key_kind(St, Item, Part, Compared) ->
    case key(St, Item, lists:reverse(Part)) of
        V when is_binary(V) ->
            case lists:member({Part, sub}, Compared) of
                true -> none;
                false -> text
            end;
        _ -> number
    end.

%% equal numbers are the same but for -0
numbers(Items, Sign) ->
    case lists:all(fun(N) -> ?IS_NUM(N) andalso N =/= -0.0 end, Items) of
        true when Sign =:= 1 -> {?SOME, lists:sort(Items)};
        true -> {?SOME, lists:reverse(lists:sort(Items))};
        false -> ?NONE
    end.

by_keys(St, Items, Keys, Sign, Later) ->
    Pairs = case Keys of
        [{number, Part, By}] -> by_number(St, Items, Part, By, []);
        _ -> by_all(St, Items, [{Kind, Part, By * Sign} || {Kind, Part, By} <- Keys], [])
    end,
    case Pairs of
        none -> ?NONE;
        _ when Sign =:= 1, Later -> {?SOME, [Item || {_, Item} <- lists:keysort(1, Pairs)]};
        _ when Sign =:= 1 ->
            {?SOME, [Item || {_, Item} <- lists:keysort(1, lists:reverse(Pairs))]};
        _ when Later -> {?SOME, backwards(lists:keysort(1, lists:reverse(Pairs)), [])};
        _ -> {?SOME, backwards(lists:keysort(1, Pairs), [])}
    end.

backwards([{_, Item} | Pairs], Items) -> backwards(Pairs, [Item | Items]);
backwards([], Items) -> Items.

by_number(St, [Item | Items], Part, Sign, Pairs) ->
    case key(St, Item, Part) of
        N when ?IS_NUM(N) -> by_number(St, Items, Part, Sign, [{Sign * N, Item} | Pairs]);
        _ -> none
    end;
by_number(_, [], _, _, Pairs) -> Pairs.

by_all(St, [Item | Items], Keys, Pairs) ->
    case keys_of(St, Item, Keys) of
        none -> none;
        Of -> by_all(St, Items, Keys, [{Of, Item} | Pairs])
    end;
by_all(_, [], _, Pairs) -> Pairs.

keys_of(St, Item, [{Kind, Part, Sign} | Keys]) ->
    case key_as(Kind, key(St, Item, Part), Sign) of
        none -> none;
        Key when Keys =:= [] -> Key;
        Key ->
            case keys_of(St, Item, Keys) of
                none -> none;
                Of -> [Key | Of]
            end
    end.

%% text that is a binary is ascii, where every way to compare text gives the same
key_as(number, N, Sign) when ?IS_NUM(N) -> Sign * N;
key_as(text, V, _) when is_binary(V) -> V;
key_as(letters, V, _) when is_binary(V) ->
    %% as localeCompare has it, letters come before their case, which has small ones first
    case element(2, arc_rt_utf8_ffi:ascii_lower(V)) of
        V -> [V | 0];
        Lower -> [Lower | << <<(other_case(C))>> || <<C>> <= V >>]
    end;
key_as(_, _, _) -> none.

other_case(C) when C >= $a, C =< $z; C >= $A, C =< $Z -> C bxor 32;
other_case(C) -> C.

%% where the steps lead, or miss when finding it runs any code
key(St, V, [{field, K} | Part]) -> key(St, arc_interp_prop_ffi:get_field(St, V, K), Part);
key(St, V, [{elem, N} | Part]) -> key(St, arc_interp_prop_ffi:get_elem(St, V, N), Part);
key(St, V, [object | Part]) when ?IS_HANDLE(V) -> key(St, V, Part);
key(St, V, [{unpack, N} | Part]) ->
    case arc_rt_lang_ffi:unpack_array(St, V, N) of
        miss -> miss;
        Values -> key(St, element(element(2, hd(Part)), Values), tl(Part))
    end;
key(St, V, [lower | Part]) when is_binary(V) ->
    key(St, element(2, arc_rt_utf8_ffi:ascii_lower(V)), Part);
key(St, V, [upper | Part]) when is_binary(V) ->
    key(St, element(2, arc_rt_utf8_ffi:ascii_upper(V)), Part);
key(_, V, [by_locale]) -> V;
key(_, V, []) -> V;
key(_, _, _) -> miss.
