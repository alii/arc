%% what threaded code remembers of the functions it calls and of what it finds on
%% prototypes. A site keeps a place in this tuple and the number of what it left
%% there. A place is emptied when what is there may no longer hold: a write to one
%% of the prototypes it was found through, or a full gc that finds the function or
%% prototype dead. So neither a site nor its function keeps the other's code alive
%%
%% A place holds {number, function} and then all that calling it takes, if known. For
%% a builtin that is {builtin, token}
%% The first place is no site's. It holds
%%   the next number
%%   places by what was looked up: a function, {prototype, key}, {function, new},
%%     {class made for, {super, function}}, or {object, own} for all that an object has
%%   places by function
%%   by prototype, what was looked up through it, and the shape it had before
%%   the free places
%% The five after it, of arc_rt_iteration_ffi, arc_rt_species_ffi, arc_rt_async_ffi,
%% arc_interp_prop_ffi and arc_rt_copying_ffi, rest on what is watched too
-module(arc_rt_callees_ffi).
-export([new/0, add/5, fill/3, unfilled/2, watch/3, is_listed/2, iterating/2, makes_arrays/3,
         promising/3, without_elements/3, hiding/4, forget/2, keep/2]).

-include("arc_rt_layout.hrl").

-define(NO_PROMISES, {none, ?NONE, false, false}).
-define(NONE_INDEXLESS, {none, none}).

new() -> {{1, #{}, #{}, #{}, []}, 0, none, ?NO_PROMISES, ?NONE_INDEXLESS, none}.

%% {place, number, callees} for a value found by looking up Sought, by way of the
%% prototypes Through. Facts are what calling it takes, {} while that isn't known
add(Sought, Through, Found, Facts, Callees) ->
    {Next, Places, ByFn, Watched, Free} = element(1, Callees),
    case Places of
        #{Sought := Place} ->
            {Place, element(1, element(Place, Callees)), fill(Found, Facts, Callees)};
        _ ->
            Fn = case Found of
                H when ?IS_HANDLE(H) -> H;
                _ -> none
            end,
            Callee = list_to_tuple([Next, Fn | tuple_to_list(Facts)]),
            {Place, Free1, Callees1} = case Free of
                [Empty | Rest] -> {Empty, Rest, setelement(Empty, Callees, Callee)};
                [] -> {tuple_size(Callees) + 1, [], erlang:append_element(Callees, Callee)}
            end,
            Watched1 = sought(Sought, Through, Watched),
            {Place, Next,
             setelement(1, Callees1,
                        {Next + 1, Places#{Sought => Place},
                         ByFn#{Fn => [Place | maps:get(Fn, ByFn, [])]}, Watched1, Free1})}
    end.

sought(Sought, Through, Watched) ->
    lists:foldl(
        fun(P, W) ->
            %% one that a snapshot brought has yet to be listed
            {Was, Soughts} = maps:get(P, W, {none, []}),
            W#{P => {Was, [Sought | lists:delete(Sought, Soughts)]}}
        end, Watched, Through).

%% ?CALLEES_ITERATION holds for as long as nobody writes to the prototypes Through
iterating(Through, Callees) -> resting(iteration, Through, Callees).

%% ?CALLEES_SPECIES is Proto for as long as nobody writes there or to Class
makes_arrays(Proto, Class, Callees) ->
    resting(species, [Proto, Class], setelement(?CALLEES_SPECIES, Callees, Proto)).

%% ?CALLEES_PROMISES is Facts, whose first is Proto, for as long as nobody writes there
%% or to Class
promising(Facts, Class, Callees) ->
    resting(promises, [element(1, Facts), Class],
            setelement(?CALLEES_PROMISES, Callees, Facts)).

%% ?CALLEES_INDEXLESS is {Array, Object} for as long as nobody writes to either of these
%% prototypes. Object has no property with an index, and Array comes right after it. What
%% is pushed onto Array itself goes unnoticed
without_elements(Array, Object, Callees) ->
    resting(indexless, [Array, Object],
            setelement(?CALLEES_INDEXLESS, Callees, {Array, Object})).

%% ?CALLEES_UNLISTED is What for as long as nobody writes to either of these prototypes:
%% {Array, Object} when no loop over names comes by a property of theirs. Object has
%% nothing behind it, and Array has Object. What is pushed onto Array goes unnoticed here too
hiding(What, Array, Object, Callees) ->
    resting(unlisted, [Array, Object], setelement(?CALLEES_UNLISTED, Callees, What)).

resting(What, Through, Callees) ->
    {Next, Places, ByFn, Watched, Free} = element(1, Callees),
    setelement(1, Callees, {Next, Places, ByFn, sought(What, Through, Watched), Free}).

not_iterating(Callees, More) ->
    case element(?CALLEES_ITERATION, Callees) of
        Times when is_integer(Times) -> Callees;
        Known -> setelement(?CALLEES_ITERATION, Callees, element(1, Known) + More)
    end.

%% without that if the realm that it is about has died
still_iterating(Callees, Lives) ->
    Known = element(?CALLEES_ITERATION, Callees),
    case is_integer(Known)
         orelse lists:all(Lives, [Next || {_, _, Next} <- tuple_to_list(Known)]) of
        true -> Callees;
        false -> not_iterating(Callees, 0)
    end.

%% what calling a function takes, for the places it was left at without
fill(H, Facts, Callees) when ?IS_HANDLE(H), Facts =/= {} ->
    case element(3, element(1, Callees)) of
        #{H := Places} -> lists:foldl(fun(Place, C) -> fill_place(Place, Facts, C) end,
                                      Callees, Places);
        _ -> Callees
    end;
fill(_, _, Callees) -> Callees.

fill_place(Place, Facts, Callees) ->
    case element(Place, Callees) of
        {_, _} = Callee ->
            setelement(Place, Callees,
                       list_to_tuple(tuple_to_list(Callee) ++ tuple_to_list(Facts)));
        _ -> Callees
    end.

%% without what calling any of Fns takes, as before their first calls
unfilled(Fns, Callees) ->
    ByFn = element(3, element(1, Callees)),
    Places = maps:from_keys(lists:append([maps:get(Fn, ByFn, []) || Fn <- Fns]), nil),
    case map_size(Places) of
        0 -> Callees;
        _ -> list_to_tuple(unfilled(tuple_to_list(Callees), 1, Places))
    end.

unfilled([Callee | Rest], Place, Places) ->
    Bare = case Places of
        #{Place := _} -> {element(1, Callee), element(2, Callee)};
        _ -> Callee
    end,
    [Bare | unfilled(Rest, Place + 1, Places)];
unfilled([], _, _) -> [].

is_listed(P, Callees) -> ?IN_MAP(P, element(4, element(1, Callees))).

%% P has become ?WATCHEDOBJ, and was of the shape Was or none
watch(P, Was, Callees) ->
    {Next, Places, ByFn, Watched, Free} = element(1, Callees),
    setelement(1, Callees, {Next, Places, ByFn, Watched#{P => {Was, []}}, Free}).

%% {the shape P had or none, callees without what was found through P}
forget(P, Callees) ->
    case element(1, Callees) of
        {_, _, _, #{P := {Was, Soughts}}, _} ->
            {Next, Places, ByFn, Watched, Free} = element(1, Callees),
            Watched1 = maps:remove(P, Watched),
            Callees1 = setelement(1, Callees, {Next, Places, ByFn, Watched1, Free}),
            Callees2 = case lists:member(iteration, Soughts) of
                true -> not_iterating(Callees1, 1);
                false -> Callees1
            end,
            Callees3 = case lists:member(species, Soughts) of
                true -> setelement(?CALLEES_SPECIES, Callees2, none);
                false -> Callees2
            end,
            Callees4 = case lists:member(promises, Soughts) of
                true -> setelement(?CALLEES_PROMISES, Callees3, ?NO_PROMISES);
                false -> Callees3
            end,
            Callees5 = case lists:member(indexless, Soughts) of
                true -> setelement(?CALLEES_INDEXLESS, Callees4, ?NONE_INDEXLESS);
                false -> Callees4
            end,
            Callees6 = case lists:member(unlisted, Soughts) of
                true -> setelement(?CALLEES_UNLISTED, Callees5, none);
                false -> Callees5
            end,
            {Was, without(Soughts, Callees6)};
        _ -> {none, Callees}
    end.

without(Soughts, Callees) ->
    {Next, Places, ByFn, Watched, Free} = element(1, Callees),
    Emptied = maps:with(Soughts, Places),
    Gone = maps:values(Emptied),
    Callees1 = lists:foldl(fun(Place, C) -> setelement(Place, C, none) end, Callees, Gone),
    ByFn1 = lists:foldl(
        fun(Place, Fns) ->
            Fn = element(2, element(Place, Callees)),
            case maps:get(Fn, Fns) -- [Place] of
                [] -> maps:remove(Fn, Fns);
                Left -> Fns#{Fn := Left}
            end
        end, ByFn, Gone),
    setelement(1, Callees1,
               {Next, maps:without(Soughts, Places), ByFn1, Watched, Gone ++ Free}).

%% only what is of cells still there, whose ids may go to others
keep(Callees0, Cells) ->
    Lives = fun(H) -> arc_rt_arena_ffi:probe(H, Cells) =/= ?STORE_FREE_CELL end,
    Callees1 = lists:foldl(
        fun({Place, None}, C) -> setelement(Place, C, None) end,
        still_iterating(Callees0, Lives),
        [{?CALLEES_SPECIES, none}, {?CALLEES_INDEXLESS, ?NONE_INDEXLESS},
         {?CALLEES_UNLISTED, none}]),
    Callees = case element(1, element(?CALLEES_PROMISES, Callees1)) of
        none -> Callees1;
        Promises ->
            case Lives(Promises) of
                true -> Callees1;
                false -> setelement(?CALLEES_PROMISES, Callees1, ?NO_PROMISES)
            end
    end,
    {Next, Places, ByFn, Watched, Free} = element(1, Callees),
    Dead = [Sought || Sought <- maps:keys(Places),
                      not case Sought of
                              {Target, {super, Fn}} -> Lives(Target) andalso Lives(Fn);
                              {P, _} -> Lives(P);
                              _ -> Lives(Sought)
                          end],
    case {Dead, maps:filter(fun(P, _) -> Lives(P) end, Watched)} of
        {[], Watched} -> Callees;
        {_, Watched1} ->
            without(Dead, setelement(1, Callees, {Next, Places, ByFn, Watched1, Free}))
    end.
