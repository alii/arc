%% Goes over a dictionary's properties in the order they were added. Each has a
%% number that says when, and those of one object are mostly close together, but for
%% the first few when it had a shape once. So in a large dictionary each can go
%% straight to its place. A sort would take longer, and its lists several times the
%% memory of what is made of them.
-module(arc_rt_in_order_ffi).
-export([foldr/3]).

-include("arc_rt_layout.hrl").

-compile({inline, [added/1, added_as/1, place/2]}).

%% there may be this many places for each property
-define(MOST_ROOM, 4).
%% those that come from a shape have their place there for a number
-define(SHAPED, ?MAX_SHAPE_SLOTS).

%% from the last one added, as lists:foldr. That isn't the order of those that have a
%% number for a name
foldr(Fun, Acc, Props) when map_size(Props) =:= 1 ->
    [{Slot, Entry}] = maps:to_list(Props),
    Fun(Slot, Entry, Acc);
foldr(Fun, Acc, Props) when map_size(Props) =< 32 ->
    %% the vm keeps a map this small sorted
    Slots = maps:from_list([{added(Entry), Slot} || Slot := Entry <- Props]),
    case map_size(Slots) =:= map_size(Props) of
        true -> from_first(maps:values(Slots), Fun, Acc, Props);
        false -> sorted(Fun, Acc, Props)
    end;
foldr(Fun, Acc, Props) when map_size(Props) < ?LARGE_DICTIONARY -> sorted(Fun, Acc, Props);
foldr(Fun, Acc, Props) ->
    case erlang:system_info(machine) of
        "BEAM" -> placed(Fun, Acc, Props);
        _ -> sorted(Fun, Acc, Props)
    end.

sorted(Fun, Acc, Props) ->
    Slots = [{added(Entry), Slot} || Slot := Entry <- Props],
    from_last(lists:reverse(lists:keysort(1, Slots)), Fun, Acc, Props).

from_last([{_, Slot} | Rest], Fun, Acc, Props) ->
    from_last(Rest, Fun, Fun(Slot, map_get(Slot, Props), Acc), Props);
from_last([], _, Acc, _) -> Acc.

from_first([Slot | Rest], Fun, Acc, Props) ->
    Fun(Slot, map_get(Slot, Props), from_first(Rest, Fun, Acc, Props));
from_first([], _, Acc, _) -> Acc.

placed(Fun, Acc, Props) ->
    {First, Last} = span(maps:values(Props), 1 bsl 59, 0),
    Room = max(Last - First + 1, 0) + ?SHAPED,
    case Room =< map_size(Props) * ?MOST_ROOM of
        true ->
            Places = atomics:new(Room, []),
            _ = [atomics:put(Places, place(added(Entry), First), Slot bsl 1 + 1)
                 || Slot := Entry <- Props],
            case from_last(Room, Places, Fun, Acc, Props, map_size(Props)) of
                shared -> sorted(Fun, Acc, Props);
                Made -> Made
            end;
        false -> sorted(Fun, Acc, Props)
    end.

%% Left is how many are still to come. One with a number for a name can share its place
%% with another, and then some never do
from_last(_, _, _, Acc, _, 0) -> Acc;
from_last(0, _, _, _, _, _) -> shared;
from_last(Place, Places, Fun, Acc, Props, Left) ->
    case atomics:get(Places, Place) of
        0 -> from_last(Place - 1, Places, Fun, Acc, Props, Left);
        Held ->
            Slot = Held bsr 1,
            Acc1 = Fun(Slot, map_get(Slot, Props), Acc),
            from_last(Place - 1, Places, Fun, Acc1, Props, Left - 1)
    end.

place(Added, _) when Added < ?SHAPED -> Added + 1;
place(Added, First) -> Added - First + ?SHAPED + 1.

%% of those that don't come from a shape
span([Entry | Rest], First, Last) ->
    case added(Entry) of
        Added when Added < ?SHAPED -> span(Rest, First, Last);
        Added -> span(Rest, min(Added, First), max(Added, Last))
    end;
span([], First, Last) -> {First, Last}.

added([_ | Meta]) -> ?META_SEQ(Meta);
added({?MOVED, _, _, Entry}) -> added_as(Entry);
added(Entry) -> added_as(Entry).

added_as({_, _, Meta}) -> ?META_SEQ(Meta);
added_as({_, Accessor}) -> element(?ACCESSORPROPERTY_SEQ, Accessor).
