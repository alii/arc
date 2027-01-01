%% closures capture a tuple of values. When the function's code wants it, the
%% first Nested of them sit in a tuple of their own
-module(arc_rt_env_ffi).
-export([nest/2, renest/2, capture/4, capture_with/4, of_stub/3]).

-compile({inline, [at/2]}).

%% bytecode.group_size
-define(GROUP_SIZE, 32).

nest(Values, 0) -> list_to_tuple(Values);
nest(Values, Nested) ->
    case drop(Nested, Values) of
        [] -> {list_to_tuple(Values)};
        Rest -> list_to_tuple([list_to_tuple(first(Nested, Values)) | Rest])
    end.

drop(0, Values) -> Values;
drop(N, [_ | Values]) -> drop(N - 1, Values).

first(0, _) -> [];
first(N, [V | Values]) -> [V | first(N - 1, Values)].

%% does the same for values already in a flat tuple
renest(Env, 0) -> Env;
renest(Env, Nested) -> nest(tuple_to_list(Env), Nested).

%% what the stub of a function has, given the captures of its code and its record
of_stub(Env, 0, Record) -> erlang:append_element(Env, Record);
of_stub(Env, _, Record) ->
    [Nested | Rest] = tuple_to_list(Env),
    list_to_tuple(tuple_to_list(Nested) ++ Rest ++ [Record]).

%% picks the parent's values at Slots. Slots count as if the parent's frame were
%% flat; From is how many of its own captures it keeps nested in slot 0
capture([], _, _, _) -> {};
capture([I], 0, L, 0) -> {at(I + 1, L)};
capture([I, J], 0, L, 0) -> {at(I + 1, L), at(J + 1, L)};
capture(Slots, Nested, L, 0) -> capture(Slots, Nested, none, L, 0, 1);
capture(Slots, Nested, L, From) -> capture(Slots, Nested, element(1, L), L, From, 2).

%% Off is where the slot after the parent's captures sits in its frame
-define(AT(I), (case I < From of
                    true -> element(I + 1, E);
                    false -> at(I - From + Off, L)
                end)).

%% a place past the end of the frame is in one of its groups, of which the last holds
%% the first ones
at(Place, L) when Place =< tuple_size(L) -> element(Place, L);
at(Place, L) ->
    Nth = Place - tuple_size(L) - 1,
    element(Nth rem ?GROUP_SIZE + 1, element(tuple_size(L) - Nth div ?GROUP_SIZE, L)).

capture([I, J], 2, E, L, From, Off) -> {{?AT(I), ?AT(J)}};
capture([I, J, T], 2, E, L, From, Off) -> {{?AT(I), ?AT(J)}, ?AT(T)};
capture([I, J, K], 3, E, L, From, Off) -> {{?AT(I), ?AT(J), ?AT(K)}};
capture([I, J, K, T], 3, E, L, From, Off) -> {{?AT(I), ?AT(J), ?AT(K)}, ?AT(T)};
capture([I, J, K, M], 4, E, L, From, Off) -> {{?AT(I), ?AT(J), ?AT(K), ?AT(M)}};
capture(Slots, Nested, E, L, From, Off) ->
    nest(values(Slots, E, L, From, Off, []), Nested).

%% captures flat, with Last after them
capture_with([], _, _, Last) -> {Last};
capture_with([I], L, 0, Last) -> {at(I + 1, L), Last};
capture_with([I, J], L, 0, Last) -> {at(I + 1, L), at(J + 1, L), Last};
capture_with(Slots, L, 0, Last) -> list_to_tuple(values(Slots, none, L, 0, 1, [Last]));
capture_with(Slots, L, From, Last) ->
    list_to_tuple(values(Slots, element(1, L), L, From, 2, [Last])).

values([], _, _, _, _, After) -> After;
values([I | Slots], E, L, From, Off, After) ->
    [?AT(I) | values(Slots, E, L, From, Off, After)].
