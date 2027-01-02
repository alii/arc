%% builtins as the callbacks of other builtins: a.map(String), a.filter(Boolean)
-module(arc_rt_native_callback_ffi).
-export([prepare/3]).

-include("arc_rt_layout.hrl").

%% Answer is miss for what General has to do
-define(FIRST(V, Answer),
        fun(St, [V | _] = Args) ->
                case Answer of
                    miss -> General(St, Args);
                    Made -> {Made, St}
                end;
           (St, Args) -> General(St, Args)
        end).
-define(ALL(Args, Answer),
        fun(St, Args) ->
            case Answer of
                miss -> General(St, Args);
                Made -> {Made, St}
            end
        end).

%% a way to call the builtin that Token names many times, where its answer most often
%% takes none of the program's code, so that nothing has to be kept ready for that.
%% General is for all else
prepare({string_n, string_constructor}, _, General) ->
    ?FIRST(V, arc_rt_ops_ffi:str_of(V));
prepare({boolean_n, boolean_constructor}, _, General) ->
    ?FIRST(V, arc_rt_val_ffi:to_boolean(V));
prepare({number_n, number_constructor}, _, General) ->
    fun(St, [V | _]) when ?IS_NUM(V) -> {V, St};
       (St, [V | _]) when ?IS_COERCIBLE(V) -> {arc_rt_ops_ffi:plus(V), St};
       (St, Args) -> General(St, Args)
    end;
prepare({Group, Which}, This, General)
  when Group =:= number_n; Which =:= global_parse_int; Which =:= global_parse_float;
       Which =:= global_is_na_n; Which =:= global_is_finite ->
    ?ALL(Args, arc_rt_number_ffi:kernel(Which, This, Args));
prepare({math_n, Which}, _, General) ->
    ?ALL(Args, arc_rt_math_ffi:math_kernel(Which, Args));
prepare({array_n, array_is_array}, _, General) ->
    fun(St, Args) ->
        case arc_rt_plain_array_ffi:call(array_is_array, St, undefined, Args) of
            {done, Is, _} -> {Is, St};
            miss -> General(St, Args)
        end
    end;
prepare(_, _, General) -> General.
