%% the functions threaded code goes straight to when it calls. A site keeps a place
%% in this tuple and the number of who it left there, and a full gc empties the places
%% of dead functions, so neither a site nor its function keeps the other's code alive
%% the first place is never a function's: it holds the next number, the places by
%% function and the free ones
-module(arc_rt_callees_ffi).
-export([new/0, add/3, fill/3, keep/2]).

-include("arc_rt_layout.hrl").

new() -> {{1, #{}, []}}.

%% {place, number, callees} for a function and a tuple of what calling it takes,
%% or {} while that isn't known
add({?HANDLE_TAG, H} = Fn, Facts, Callees) ->
    {Next, Places, Free} = element(1, Callees),
    case Places of
        #{H := Place} ->
            {Place, element(1, element(Place, Callees)), fill(Fn, Facts, Callees)};
        _ ->
            Callee = list_to_tuple([Next, H | tuple_to_list(Facts)]),
            {Place, Free1, Callees1} = case Free of
                [Empty | Rest] -> {Empty, Rest, setelement(Empty, Callees, Callee)};
                [] -> {tuple_size(Callees) + 1, [], erlang:append_element(Callees, Callee)}
            end,
            {Place, Next, setelement(1, Callees1, {Next + 1, Places#{H => Place}, Free1})}
    end.

%% what calling a function takes, for the place it may have been left without
fill({?HANDLE_TAG, H}, Facts, Callees) ->
    {_, Places, _} = element(1, Callees),
    case Places of
        #{H := Place} when Facts =/= {} ->
            case element(Place, Callees) of
                {_, _} = Callee ->
                    setelement(Place, Callees,
                               list_to_tuple(tuple_to_list(Callee) ++ tuple_to_list(Facts)));
                _ -> Callees
            end;
        _ -> Callees
    end.

%% only those whose cells are still there
keep(Callees, Cells) ->
    [{Next, Places, Free} | All] = tuple_to_list(Callees),
    case maps:filter(fun(H, _) -> arc_rt_arena_ffi:probe(H, Cells) =/= ?STORE_FREE_CELL end,
                     Places) of
        Kept when map_size(Kept) =:= map_size(Places) -> Callees;
        Kept ->
            Emptied = maps:values(maps:without(maps:keys(Kept), Places)),
            list_to_tuple([{Next, Kept, Emptied ++ Free} | [kept(Callee, Kept) || Callee <- All]])
    end.

kept(none, _) -> none;
kept(Callee, Kept) ->
    case is_map_key(element(2, Callee), Kept) of
        true -> Callee;
        false -> none
    end.
