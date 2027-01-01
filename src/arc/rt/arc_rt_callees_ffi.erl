%% what threaded code remembers of the functions it calls and of what it finds on
%% prototypes. A site keeps a place in this tuple and the number of what it left
%% there. A place is emptied when what is there may no longer hold: a write to one
%% of the prototypes it was found through, or a full gc that finds the function or
%% prototype dead. So neither a site nor its function keeps the other's code alive
%%
%% A place holds {number, function} and then all that calling it takes, if known.
%% The first place is no site's. It holds
%%   the next number
%%   places by what was looked up: a function, or {prototype, key}
%%   places by function
%%   by prototype, what was looked up through it, and the shape it had before
%%   the free places
%% The one after it is arc_rt_iteration_ffi's, and rests on watched prototypes too
-module(arc_rt_callees_ffi).
-export([new/0, add/5, fill/3, unfilled/2, watch/3, iterating/2, forget/2, keep/2]).

-include("arc_rt_layout.hrl").

new() -> {{1, #{}, #{}, #{}, []}, 0}.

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
iterating(Through, Callees) ->
    {Next, Places, ByFn, Watched, Free} = element(1, Callees),
    setelement(1, Callees,
               {Next, Places, ByFn, sought(iteration, Through, Watched), Free}).

not_iterating(Callees, More) ->
    case element(?CALLEES_ITERATION, Callees) of
        Times when is_integer(Times) -> Callees;
        Known -> setelement(?CALLEES_ITERATION, Callees, element(1, Known) + More)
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
            {Was, without(Soughts, case lists:member(iteration, Soughts) of
                                       true -> not_iterating(Callees1, 1);
                                       false -> Callees1
                                   end)};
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
    Callees = not_iterating(Callees0, 0),
    {Next, Places, ByFn, Watched, Free} = element(1, Callees),
    Lives = fun(H) -> arc_rt_arena_ffi:probe(H, Cells) =/= ?STORE_FREE_CELL end,
    Dead = [Sought || Sought <- maps:keys(Places),
                      not Lives(case Sought of {P, _} -> P; _ -> Sought end)],
    case {Dead, maps:filter(fun(P, _) -> Lives(P) end, Watched)} of
        {[], Watched} -> Callees;
        {_, Watched1} ->
            without(Dead, setelement(1, Callees, {Next, Places, ByFn, Watched1, Free}))
    end.
