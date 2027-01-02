-module(arc_rt_store_ffi).
-export([throw/2, is_handle/1,
         cell_get/2, cell_kept/2, callee_get/2, opened/1, cell_new/2, cells_new/2, cell_set/3,
         kept_set/3, code_set/3, box_get/2, box_set/3, set_stored/3,
         global_written/1, watched/2, is_watched/2, watched_written/2, new_iter_result/3, iter_result_shape/0, listed_written/2,
         shared_start/1, once_for_start/2, shared_as/2, with_room/2, binaries_piled_up/0, collected/0, free_after/0,
         without_garbage/1,
         weighed/2, with_large/3, with_shared/2, much_in/2, numbers_grown/3, weighed_text/2,
         with_joined/2, with_joined/3, with_made/2, small_promise/3, new_array/2, new_array_of/2,
         compact_array/1]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

-compile({inline, [opened/1, compact_shaped/1, compact_view/1, compact_buffer/1, made/2,
                   put_cell/3]}).

%% in words
-define(ROOM, 46422).
%% and how much it is for a run that the engine has collected in so many times
-define(MORE_ROOM, 121536).
-define(MANY_COLLECTIONS, 4).
-define(COLLECTIONS, arc_collections).
-define(ROOM_FOR_BINARIES, arc_room_for_binaries).
%% when the next rest after a run may come, and how many words there must be for it. It
%% comes a hundred times as long after the last as that took, but some milliseconds' worth
%% of them may come early, so that the last of a few runs in a row still gets one
-define(RESTED, arc_rested).
-define(REST_EARLY, 20).
%% how much the binaries took that were alive at the last look, or freeing. That may
%% double, and become 32 MB more in any case, before the next look at which are alive
-define(BINARIES, arc_binaries).
-define(MUCH_MORE, 4000000).
%% whether one of more than so many bytes was made since then
-define(LONG_MADE, arc_long_made).
-define(LONG, 185688).
%% how many small collections the VM had since its last full one, how many old words there
%% may be before the next, and how many that one kept, or {swept, How many} right after one
-define(OLD_WORDS, arc_old_words).
%% so few that it doesn't matter how many more there are of garbage
-define(MUCH, 500000).
-define(IS_TABLE(Tag), (Tag =:= ?MAPOBJ_TAG orelse Tag =:= ?SETOBJ_TAG)).

cell_get(St, Id) when ?IS_HANDLE(Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, _, _, _, _, _} = Cell -> Cell;
        ?STORE_FREE_CELL -> dangling(<<"cell_get">>);
        Cell -> opened(Cell)
    end.

cell_kept(St, Id) when ?IS_HANDLE(Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        ?STORE_FREE_CELL -> dangling(<<"cell_kept">>);
        Cell -> Cell
    end.

callee_get(St, Id) when ?IS_HANDLE(Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SCLOSURE_TAG, _, _, _, _} = Closure -> Closure;
        {?SOBJECT_TAG, {?BYTECODEFN_TAG, Template, Env, Home, _, Unit, _}, _, _, _, _} ->
            {?SCLOSURE_TAG, Template, Env, Home, Unit};
        ?STORE_FREE_CELL -> dangling(<<"callee_get">>);
        Cell -> opened(Cell)
    end.

%% a cell as most code wants it
opened(Cell) when ?IS_SHAPED(Cell) ->
    {?SSHAPEDOBJECT_TAG, ?HELD_SHAPE(Cell), ?SHAPED_PROTO(Cell), Cell};
opened({?SARRAY_TAG, {}, Proto}) ->
    {?SOBJECT_TAG, {?ARRAYOBJ_TAG, 0}, Proto, #{}, ?ELEMS_NONE, true};
opened({?SARRAY_TAG, Items, Proto}) ->
    {?SOBJECT_TAG, {?ARRAYOBJ_TAG, ?ITEM_COUNT(Items)}, Proto, #{}, {?ELEMS_DENSE, Items}, true};
opened(Cell) when element(1, Cell) =:= ?SCLOSURE_TAG -> opened_closure(Cell);
opened({?SARGUMENTS_TAG, Items, Callee, Shared}) ->
    opened_arguments(Items, Callee, Shared);
opened({?SGENERATOR_TAG, Proto, Body}) ->
    {?SOBJECT_TAG, {?GENERATOROBJ_TAG, Body}, {?SOME, Proto}, #{}, ?ELEMS_NONE, true};
opened({?SPROMISE_TAG, Stage, Proto, Held}) ->
    {State, Handled} = case Stage of
        ?STAGE_PENDING -> {{?PROMISEPENDING_TAG, Held, 0}, Held =/= []};
        ?STAGE_FULFILLED -> {{?PROMISEFULFILLED_TAG, Held}, true};
        ?STAGE_REJECTED -> {{?PROMISEREJECTED_TAG, Held}, false};
        ?STAGE_CAUGHT -> {{?PROMISEREJECTED_TAG, Held}, true}
    end,
    {?SOBJECT_TAG, {?PROMISEOBJ_TAG, State, Handled}, Proto, #{}, ?ELEMS_NONE, true};
opened({?STYPEDARRAY_TAG, Buf, Kind, Offset, Len, Proto}) ->
    {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, {?SOME, Proto}, #{},
     ?ELEMS_NONE, true};
opened({?SBUFFER_TAG, Bytes, Proto}) ->
    {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, {bytes, Bytes, ?NONE}}, {?SOME, Proto}, #{},
     ?ELEMS_NONE, true};
opened(Cell) -> Cell.

%% §10.4.4.6 and §10.4.4.7. Its properties are its first, so they have the lowest
%% seqs
opened_arguments(Items, Callee, Shared) ->
    Length = ?ITEM_COUNT(Items),
    {Mapped, CalleeEntry} =
        case Callee of
            undefined ->
                Thrower = {?SOME, element(?REALMSHARED_THROW_TYPE_ERROR, Shared)},
                {?NONE, {?KEY_TEXT(?CALLEE_KEY),
                         {?ACCESSORPROPERTY_TAG, Thrower, Thrower, false, false, 1}}};
            _ -> {{?SOME, []}, ?HIDDEN_ENTRY(?CALLEE_KEY, Callee, 1)}
        end,
    {?SOBJECT_TAG, {?ARGUMENTSOBJ_TAG, Length, Mapped},
     element(?REALMSHARED_OBJECT_PROTO, Shared),
     #{?KEY_ID(?LENGTH_KEY) => ?HIDDEN_ENTRY(?LENGTH_KEY, Length, 0),
       ?KEY_ID(?CALLEE_KEY) => CalleeEntry,
       ?KEY_ID(?SYMBOL_ITERATOR) =>
           ?HIDDEN_ENTRY(?SYMBOL_ITERATOR, element(?REALMSHARED_ARRAY_VALUES, Shared), 2)},
     {?ELEMS_DENSE, Items}, true}.

opened_closure({_, Template, Env, Home, Unit}) ->
    {?SOBJECT_TAG,
     {?BYTECODEFN_TAG, Template, Env, Home, ?NONE, Unit, ?CLOSURE_BIRTH(Template, Unit)},
     ?CLOSURE_PROTO(Template, Unit), #{}, ?ELEMS_NONE, true}.

%% and as the heap keeps it
compact_shaped({_, Shape, Proto, Slots}) ->
    case Slots of
        _ when ?HELD_SHAPE(Slots) =:= Shape, ?SHAPED_PROTO(Slots) =:= Proto -> Slots;
        _ -> setelement(1, setelement(2, Slots, Proto), Shape)
    end.

compact_array({?SOBJECT_TAG, {_, Len}, Proto, Props, Els, true} = Cell) when Props =:= #{} ->
    case Els of
        {?ELEMS_DENSE, {?VEC_TAG, Len, _, _, _, _} = Items} -> {?SARRAY_TAG, Items, Proto};
        {?ELEMS_DENSE, Items} when element(1, Items) =/= ?VEC_TAG, tuple_size(Items) =:= Len ->
            {?SARRAY_TAG, Items, Proto};
        ?ELEMS_NONE when Len =:= 0 -> {?SARRAY_TAG, {}, Proto};
        _ -> Cell
    end;
compact_array(Cell) -> Cell.

compact_closure({?SOBJECT_TAG, {_, Template, Env, Home, ?NONE, Unit, _}, _, Props, _, _} = Cell)
  when Props =:= #{} ->
    Small = {?SCLOSURE_TAG, Template, Env, Home, Unit},
    case opened_closure(Small) of
        Cell -> Small;
        _ -> Cell
    end;
compact_closure(Cell) -> Cell.

compact_generator({?SOBJECT_TAG, {_, Body}, {?SOME, Proto}, Props, ?ELEMS_NONE, true})
  when Props =:= #{} ->
    {?SGENERATOR_TAG, Proto, Body};
compact_generator(Cell) -> Cell.

compact_promise({?SOBJECT_TAG, {_, State, Handled}, Proto, Props, ?ELEMS_NONE, true} = Cell)
  when Props =:= #{} ->
    case State of
        {?PROMISEPENDING_TAG, _, Turn} when Turn =/= 0 -> Cell;
        {?PROMISEPENDING_TAG, [], _} when Handled -> Cell;
        _ -> small_promise(State, Handled, Proto)
    end;
compact_promise(Cell) -> Cell.

compact_view({?SOBJECT_TAG, {_, Buf, Kind, Offset, {?SOME, Len}}, {?SOME, Proto}, Props,
              ?ELEMS_NONE, true}) when Props =:= #{} ->
    {?STYPEDARRAY_TAG, Buf, Kind, Offset, Len, Proto};
compact_view(Cell) -> Cell.

compact_buffer({?SOBJECT_TAG, {_, {bytes, Bytes, ?NONE}}, {?SOME, Proto}, Props, ?ELEMS_NONE,
                true}) when Props =:= #{} ->
    {?SBUFFER_TAG, Bytes, Proto};
compact_buffer(Cell) -> Cell.

small_promise({?PROMISEPENDING_TAG, Reactions, 0}, _, Proto) ->
    {?SPROMISE_TAG, ?STAGE_PENDING, Proto, Reactions};
small_promise({?PROMISEFULFILLED_TAG, V}, _, Proto) ->
    {?SPROMISE_TAG, ?STAGE_FULFILLED, Proto, V};
small_promise({?PROMISEREJECTED_TAG, V}, Handled, Proto) ->
    Stage = case Handled of true -> ?STAGE_CAUGHT; false -> ?STAGE_REJECTED end,
    {?SPROMISE_TAG, Stage, Proto, V}.

cell_new(St, Cell) when tuple_size(St) =:= ?AGENT_SIZE ->
    case Cell of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, Els, _} ->
            {Made, St1} = made(St, compact_array(Cell)),
            case Len > 64 of
                true when ?IS_DENSE(Els) -> {Made, weighed(St1, Len)};
                _ -> {Made, St1}
            end;
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, _, _, _, _}, _, _, _, _} ->
            made(St, compact_view(Cell));
        {?SBUFFER_TAG, Bytes, _} ->
            {Made, St1} = made(St, Cell),
            {Made, weighed_bytes(St1, byte_size(Bytes))};
        {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, {bytes, Bytes, _}}, _, _, _, _} ->
            {Made, St1} = made(St, compact_buffer(Cell)),
            {Made, weighed_bytes(St1, byte_size(Bytes))};
        {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, {chunked, _, Size, _, _, _, _}}, _, _, _, _} ->
            {Made, St1} = made(St, Cell),
            {Made, weighed_bytes(St1, Size)};
        {?SOBJECT_TAG, {Tag, Table}, _, _, _, _}
          when ?IS_TABLE(Tag), not ?IS_FEW(Table) ->
            {Made, St1} = made(St, Cell),
            {Made, weighed(St1, element(?ORDERED_NEXT_SEQ, Table) bsl 2)};
        {?SOBJECT_TAG, ?ORDINARY, _, Props, Els, _} when ?MAY_BE_LARGE(Props, Els) ->
            {Made, St1} = made(St, Cell),
            {Made, with_large(St1, Props, Els)};
        {?SSHAPEDOBJECT_TAG, _, _, _} -> made(St, compact_shaped(Cell));
        {?SOBJECT_TAG, Kind, _, _, _, _} when element(1, Kind) =:= ?BYTECODEFN_TAG ->
            made(St, compact_closure(Cell));
        {?SOBJECT_TAG, {?PROMISEOBJ_TAG, _, _}, _, _, _, _} -> made(St, compact_promise(Cell));
        {?SARRAY_TAG, {?VEC_TAG, Len, _, _, _, _}, _} when Len > 64 ->
            {Made, St1} = made(St, Cell),
            {Made, weighed(St1, Len)};
        {?SARGUMENTS_TAG, {?VEC_TAG, Len, _, _, _, _}, _, _} when Len > 64 ->
            {Made, St1} = made(St, Cell),
            {Made, weighed(St1, Len)};
        _ -> made(St, Cell)
    end.

made(St, Cell) ->
    Id = element(?AGENT_NEXT_ID, St),
    {Id, ?ALLOC_CELL(St, element(?AGENT_CELLS, St), Id, Cell)}.

%% the agent with Cells, of which none weighs much, at the next ids
cells_new(St, Cells) when tuple_size(St) =:= ?AGENT_SIZE ->
    First = element(?AGENT_NEXT_ID, St),
    Arena = arc_rt_arena_ffi:add(First, Cells, element(?AGENT_CELLS, St)),
    setelement(?AGENT_NEXT_ID, setelement(?AGENT_CELLS, St, Arena), First + length(Cells)).

weighed_bytes(St, Size) ->
    Size > ?LONG andalso put(?LONG_MADE, true),
    weighed(St, Size bsr 3).

weighed(St, Elements) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_GC_AT, St,
               element(?AGENT_GC_AT, St) - (Elements bsr ?ELEMENTS_PER_CELL_BITS)).

%% the agent after it got an object with these of its own
with_large(St, Props, Elems) ->
    case much_in(Props, Elems) of
        Much when Much > 256 -> weighed(St, Much);
        _ -> St
    end.

%% and after one that shares them with another for as long as neither is written to
with_shared(St, {?SARRAY_TAG, Items, _}) -> with_large(St, #{}, {?ELEMS_DENSE, Items});
with_shared(St, {?SOBJECT_TAG, _, _, Props, Elems, _}) ->
    weighed(St, much_in(Props, Elems) bsr 4);
with_shared(St, _) -> St.

%% in elements of an array
much_in(Props, {?ELEMS_SPARSE, Map}) -> (map_size(Props) + map_size(Map)) bsl 2;
much_in(Props, {?ELEMS_DENSE, Items}) -> (map_size(Props) bsl 2) + ?ITEM_COUNT(Items);
much_in(Props, _) -> map_size(Props) bsl 2.

numbers_grown(St, Was, Elems) ->
    case much_in(#{}, Elems) =:= much_in(#{}, Was) of
        true -> St;
        false -> weighed(St, 256)
    end.

%% the agent after an operator made the long text V
with_joined(St, {?STR_TAG, Text, _, _}) -> with_joined(St, Text, 1);
with_joined(St, V) -> with_joined(St, V, 1).

%% the same where V stands for Count such texts
with_joined(St, V, Count) ->
    case ?ROOM_OF(V) of
        Room when ?NEW_ROOM(Room, V) ->
            room_for_bytes(Room),
            weighed_text(St, Room * Count);
        _ -> St
    end.

%% the agent after a builtin made the long text V. A piece of a longer one takes
%% nothing new
with_made(St, V) ->
    case ?ROOM_OF(V) of
        Room when Room =< 2 * byte_size(V) ->
            room_for_bytes(Room),
            weighed_text(St, Room);
        _ -> St
    end.

weighed_text(St, Bytes) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_GC_AT, St, element(?AGENT_GC_AT, St) - (Bytes bsr ?TEXT_PER_CELL_BITS)).

%% a persistent term is on no process's heap, so neither collecting nor sending
%% copies it. new code for anything that may have made it makes it again
shared_start(Make) ->
    case erlang:system_info(machine) of
        "BEAM" ->
            case shared() of
                none -> share_start(Make);
                St -> St
            end;
        %% atomvm has no such thing
        _ -> Make()
    end.

shared() ->
    case persistent_term:get(?MODULE, none) of
        {Modules, Versions, St} ->
            case versions(Modules) of
                Versions -> St;
                _ -> none
            end;
        none -> none
    end.

%% putting one over another costs every process a collection, so one that some
%% other process has put there in the meantime stays
share_start(Make) ->
    Made = Make(),
    Meta = setelement(?STOREMETA_HOOKS, ?STORED(?STORE_META, Made), none),
    St = set_stored(?STORE_OPS, set_stored(?STORE_META, Made, Meta), none),
    case shared() of
        none ->
            Modules = [M || M <- erlang:loaded(), is_runtime(atom_to_list(M))],
            persistent_term:put(?MODULE, {Modules, versions(Modules), St}),
            element(3, persistent_term:get(?MODULE));
        Theirs -> Theirs
    end.

shared_as(Name, Engine) ->
    case erlang:system_info(machine) of
        "BEAM" ->
            persistent_term:put({?MODULE, shared, Name}, Engine),
            persistent_term:get({?MODULE, shared, Name});
        _ -> Engine
    end.

%% something about the shared start that takes long to work out
once_for_start(Key, Make) ->
    case erlang:system_info(machine) =:= "BEAM" andalso persistent_term:get(?MODULE, none) of
        {_, Versions, _} ->
            case persistent_term:get({?MODULE, Key}, none) of
                {Versions, Known} -> Known;
                _ ->
                    Made = Make(),
                    persistent_term:put({?MODULE, Key}, {Versions, Made}),
                    Made
            end;
        _ -> Make()
    end.

%% not the modules scripts compile to, which come and go
is_runtime("arc@" ++ _) -> true;
is_runtime("arc_" ++ Name) -> lists:suffix("_ffi", Name);
is_runtime(_) -> false.

versions(Modules) -> [erlang:module_loaded(M) andalso M:module_info(md5) || M <- Modules].

%% running code makes short-lived terms without end, and a heap sized for what
%% little it keeps would be collected every few hundred of them
with_room(CollectAfter, Run) ->
    case get(?COLLECTIONS) of
        undefined -> given_room(CollectAfter, Run);
        %% one within another has the room already, and only gives back what more it got
        Outer ->
            put(?COLLECTIONS, 0),
            try Run()
            after
                case put(?COLLECTIONS, Outer) of
                    {minor_gcs, _, Words} -> process_flag(min_heap_size, Words);
                    _ -> ok
                end
            end
    end.

given_room(CollectAfter, Run) ->
    try process_flag(min_heap_size, ?ROOM) of
        Words ->
            Words > ?ROOM andalso process_flag(min_heap_size, Words),
            case get(?ROOM_FOR_BINARIES) of
                %% what every process starts with
                ?ROOM -> in_room(CollectAfter, Run, Words);
                Known ->
                    Binaries = process_flag(min_bin_vheap_size, ?ROOM),
                    case max(Binaries, case Known of undefined -> ?ROOM; _ -> Known end) of
                        ?ROOM -> ok;
                        Room -> process_flag(min_bin_vheap_size, Room)
                    end,
                    %% finding out goes through every message that waits for the process, so
                    %% only the first run does, and the others go by the last collection
                    Known =:= undefined andalso binaries_piled_up(),
                    try in_room(CollectAfter, Run, Words)
                    after
                        process_flag(min_bin_vheap_size, Binaries)
                    end
            end
    catch
        %% not flags atomvm has
        error:badarg -> Run()
    end.

in_room(CollectAfter, Run, Words) ->
    put(?COLLECTIONS, 0),
    Result =
        try Run()
        after
            erase(?COLLECTIONS),
            process_flag(min_heap_size, Words)
        end,
    case CollectAfter andalso get(?RESTED) of
        false -> ok;
        undefined -> rest(erlang:monotonic_time(), ?ROOM);
        {Due, Much} ->
            case erlang:monotonic_time() of
                Now when Now < Due -> ok;
                Now -> rest(Now, Much)
            end
    end,
    Result.

%% A process collects only while it runs. If this was its last run for a while, all the
%% room it got and the garbage in there would stay until the next. So they go now, unless
%% little can, a message waits, or doing it so often took more than 1% of the time
rest(Now, Much) ->
    case process_info(self(), heap_size) of
        {_, Size} when Size >= ?ROOM ->
            case process_info(self(), message_queue_len) of
                {_, 0} -> rest_from(Now, Much);
                _ -> ok
            end;
        _ -> ok
    end.

rest_from(Now, Much) ->
    case process_info(self(), total_heap_size) of
        {_, Before} when Before >= Much ->
            erlang:garbage_collect(),
            {_, After} = process_info(self(), total_heap_size),
            %% a word takes about 5 ns
            Took = erlang:convert_time_unit(5 * After, nanosecond, native),
            Early = erlang:convert_time_unit(?REST_EARLY, millisecond, native),
            Due = case get(?RESTED) of
                {Last, _} -> max(Last, Now - Early);
                undefined -> Now - Early
            end,
            put(?RESTED, {Due + 100 * Took, max(?ROOM, 2 * After)});
        _ -> ok
    end.

without_garbage(Kept) ->
    erlang:garbage_collect(),
    Kept.

%% A run that goes on making objects gets more room. Most of them are garbage when the
%% engine next collects, and with room for all until then the VM needn't copy them once
collected() ->
    get(?BINARIES) =:= freeing andalso free_binaries(),
    case get(?COLLECTIONS) of
        undefined -> nil;
        N when is_integer(N), N < ?MANY_COLLECTIONS -> put(?COLLECTIONS, N + 1);
        N when is_integer(N) ->
            Words = process_flag(min_heap_size, ?MORE_ROOM),
            Words > ?MORE_ROOM andalso process_flag(min_heap_size, Words),
            put(?COLLECTIONS, {minor_gcs, minor_gcs(), Words});
        {minor_gcs, Before, Words} ->
            Now = case minor_gcs() of
                %% all had room, and this is the time to drop them
                N when N =:= Before; N =:= Before + 1 ->
                    erlang:garbage_collect(self(), [{type, minor}]),
                    minor_gcs();
                N -> N
            end,
            put(?COLLECTIONS, {minor_gcs, Now, Words})
    end,
    nil.

minor_gcs() ->
    {garbage_collection, Flags} = process_info(self(), garbage_collection),
    {_, Minors} = lists:keyfind(minor_gcs, 1, Flags),
    Minors.

%% The room for old binaries never grows by itself. While a process keeps more than
%% that, like the text of a big script, it goes on making full collections however
%% long it has had them.
%% Also says whether there are so many more binaries than were alive that what has got
%% old in the engine may be what keeps them
binaries_piled_up() ->
    get(?BINARIES) =:= freeing andalso free_binaries(),
    case get(?ROOM_FOR_BINARIES) of
        undefined ->
            try look_at_old(undefined, 0)
            catch
                %% something else that atomvm doesn't have
                error:badarg -> false
            end;
        Needed ->
            %% without long ones there's only something to see after a collection of the
            %% VM's, and looking takes a fifth of what a small one of the engine's does
            IsLong = erase(?LONG_MADE) =:= true,
            case {minor_gcs(), get(?OLD_WORDS)} of
                {0, {_, _, Alive}} ->
                    put(?OLD_WORDS, {swept, Alive}),
                    look_at_old(Needed, 0);
                {0, _} -> IsLong andalso look_at_old(Needed, 0);
                {Minors, {Minors, _, _}} when Minors > 1, not IsLong -> false;
                {Minors, _} -> look_at_old(Needed, Minors)
            end
    end.

look_at_old(Needed, Minors) ->
    {_, Info} = process_info(self(), garbage_collection_info),
    #{bin_vheap_size := Young, bin_old_vheap_size := Old, bin_old_vheap_block_size := Room} =
        Sizes = maps:from_list(Info),
    %% what a full collection keeps is old after the next one. Later on much of what's
    %% old is garbage, and room for that would only let more of it gather
    case Needed of
        undefined -> make_room(Young + Old, Room);
        _ when Minors =:= 1 -> make_room(Old, Room);
        _ -> ok
    end,
    Minors > 0 andalso swept(Minors, Sizes),
    piled_up(Young + Old, get(?BINARIES)).


piled_up(Now, Alive) when is_integer(Alive), Now - Alive >= max(?MUCH_MORE, Alive) ->
    free_after(),
    true;
piled_up(Now, Alive) ->
    Now < Alive andalso put(?BINARIES, Now),
    false.

%% the VM's own full collection follows the engine's next one
free_after() ->
    put(?BINARIES, freeing),
    nil.

%% once the engine has let go of them
free_binaries() ->
    erlang:garbage_collect(),
    {_, Info} = process_info(self(), garbage_collection_info),
    {_, Alive} = lists:keyfind(bin_vheap_size, 1, Info),
    Needed = max(?ROOM, 2 * Alive),
    put(?BINARIES, Alive),
    put(?ROOM_FOR_BINARIES, Needed),
    process_flag(min_bin_vheap_size, Needed).

%% A full collection of the VM's leaves a block as big as all that there was before it, so
%% long as a quarter of that is alive, and the next one only comes when the block is full
%% again. Where the last one freed more than half and hardly more is alive than at the one
%% before, this one comes as soon as there is as much garbage as there was alive
swept(Minors, #{old_heap_size := Used, old_heap_block_size := Block}) ->
    case get(?OLD_WORDS) of
        {Before, Room, Alive} when Minors >= Before, Used > Room ->
            put(?OLD_WORDS, {swept, Alive}),
            erlang:garbage_collect();
        {Before, Room, Alive} when Minors >= Before -> put(?OLD_WORDS, {Minors, Room, Alive});
        undefined -> put(?OLD_WORDS, {Minors, Block, Used});
        Last ->
            Room = case 5 * element(tuple_size(Last), Last) > 4 * Used of
                true when Block > 2 * Used, Used > ?MUCH -> 2 * Used;
                _ -> Block
            end,
            put(?OLD_WORDS, {Minors, Room, Used})
    end.

%% the same as soon as something that long is made: what runs next may look at it for a
%% long time and make nothing that the engine has to collect
room_for_bytes(Bytes) when Bytes > ?LONG ->
    put(?LONG_MADE, true),
    case get(?ROOM_FOR_BINARIES) of
        Room when is_integer(Room), Bytes div 4 > Room -> make_room(Bytes div 8, Room);
        _ -> nil
    end;
room_for_bytes(_) -> nil.

make_room(Held, Room) ->
    Needed = case Held > ?ROOM div 2 of
        true -> 2 * Held;
        false -> ?ROOM
    end,
    put(?ROOM_FOR_BINARIES, Needed),
    Needed > ?ROOM andalso 2 * Held > Room andalso
        process_flag(min_bin_vheap_size, Needed),
    nil.

new_iter_result(St, V, Done) -> cell_new(St, ?ITER_RESULT(St, V, Done)).

%% §7.3.18 an array of the running realm with Values in it
new_array(St, Values) -> new_array_of(St, arc_tree_array_ffi:from_list(Values)).

new_array_of(St, Items) ->
    Proto = ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St)),
    cell_new(St, {?SARRAY_TAG, Items, Proto}).

iter_result_shape() -> ?ITER_RESULT_HELD.

%% drops whatever was remembered of the cell as it stood
cell_set(St, Id, Cell) when ?IS_HANDLE(Id), tuple_size(St) =:= ?AGENT_SIZE ->
    Store = element(?AGENT_STORE, St),
    case Cell of
        {?SOBJECT_TAG, ?GLOBALOBJ, _, _, _, _} ->
            global_written(forget(put_cell(St, Id, Cell), Store, Id));
        {?SOBJECT_TAG, ?WATCHEDOBJ, _, _, _, _} ->
            watched_written(forget(put_cell(St, Id, Cell), Store, Id), Id);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, Els, _} ->
            St1 = put_cell(St, Id, compact_array(Cell)),
            listed_written(case Len > 64 of
                               true when ?IS_DENSE(Els) ->
                                   forget(array_grown(St, St1, Id, Len), Store, Id);
                               _ -> forget(St1, Store, Id)
                           end, Id);
        {?SOBJECT_TAG, Kind, _, _, _, _} when element(1, Kind) =:= ?BYTECODEFN_TAG ->
            listed_written(forget(put_cell(St, Id, compact_closure(Cell)), Store, Id), Id);
        {?SOBJECT_TAG, Kind, _, _, _, _} when ?IS_LISTED_KIND(Kind) ->
            listed_written(forget(put_cell(St, Id, Cell), Store, Id), Id);
        {?SOBJECT_TAG, {Tag, Table}, _, _, _, _} when ?IS_TABLE(Tag) ->
            St1 = put_cell(St, Id, Cell),
            St2 = case arena_get(Id, element(?AGENT_CELLS, St)) of
                {?SOBJECT_TAG, {Tag, Was}, _, _, _, _} -> ?TABLE_GROWN(St1, Was, Table);
                _ -> St1
            end,
            forget(St2, Store, Id);
        {?SSHAPEDOBJECT_TAG, _, _, _} ->
            forget(put_cell(St, Id, compact_shaped(Cell)), Store, Id);
        {?SOBJECT_TAG, {?GENERATOROBJ_TAG, _}, _, _, _, _} ->
            forget(put_cell(St, Id, compact_generator(Cell)), Store, Id);
        {?SOBJECT_TAG, {?PROMISEOBJ_TAG, _, _}, _, _, _, _} ->
            forget(put_cell(St, Id, compact_promise(Cell)), Store, Id);
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, _, _, _, _}, _, _, _, _} ->
            forget(put_cell(St, Id, compact_view(Cell)), Store, Id);
        {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, _}, _, _, _, _} ->
            forget(put_cell(St, Id, compact_buffer(Cell)), Store, Id);
        _ -> forget(put_cell(St, Id, Cell), Store, Id)
    end.

%% cell_set for a function that only gets other code, which those who know its properties
%% don't need to hear of
code_set(St, Id, {?SOBJECT_TAG, Kind, _, _, _, _} = Cell)
  when element(1, Kind) =:= ?BYTECODEFN_TAG ->
    forget(put_cell(St, Id, compact_closure(Cell)), element(?AGENT_STORE, St), Id);
code_set(St, Id, Cell) -> cell_set(St, Id, Cell).

%% cell_set for an object with a shape, as the heap keeps it
kept_set(St, Id, Cell) when ?IS_SHAPED(Cell) ->
    forget(put_cell(St, Id, Cell), element(?AGENT_STORE, St), Id).

put_cell(St, Id, Cell) ->
    with_cells(St, arc_rt_arena_ffi:set(Id, Cell, element(?AGENT_CELLS, St))).

array_grown(St, St1, Id, Len) ->
    case opened(arena_get(Id, element(?AGENT_CELLS, St))) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Was}, _, _, Els, _} when ?IS_DENSE(Els) ->
            weighed(St1, max(Len - Was, 0));
        _ -> weighed(St1, Len)
    end.

forget(St, Store, Id)
  when not ?IN_MAP(Id, element(?STORE_PLAIN_WRITE_PROTOS, Store)),
       not ?IN_MAP(Id, element(?STOREMETA_PLAIN_INDEX_PROTOS, element(?STORE_META, Store))) ->
    St;
forget(St, Store, Id) ->
    Store1 = case ?IN_MAP(Id, element(?STORE_PLAIN_WRITE_PROTOS, Store)) of
        true -> setelement(?STORE_PLAIN_WRITE_PROTOS, Store, #{});
        false -> Store
    end,
    Meta = element(?STORE_META, Store),
    Store2 = case ?IN_MAP(Id, element(?STOREMETA_PLAIN_INDEX_PROTOS, Meta)) of
        true ->
            setelement(?STORE_META, Store1,
                       setelement(?STOREMETA_PLAIN_INDEX_PROTOS, Meta, #{}));
        false -> Store1
    end,
    setelement(?AGENT_STORE, St, Store2).

global_written(St) when tuple_size(St) =:= ?AGENT_SIZE ->
    case element(?AGENT_STORE, St) of
        Store when tuple_size(Store) =:= ?STORE_SIZE ->
            Epoch = element(?STORE_GLOBAL_EPOCH, Store) + 1,
            setelement(?AGENT_GLOBALS,
                       setelement(?AGENT_STORE, St,
                                  setelement(?STORE_GLOBAL_EPOCH, Store, Epoch)),
                       #{})
    end.

%% has every write to the prototype Id noticed from now on
watched(Id, St) when tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arena_get(Id, Cells),
    case Cell of
        {?SOBJECT_TAG, ?WATCHEDOBJ, _, _, _, _} -> St;
        {?SOBJECT_TAG, Kind, _, _, _, _} when ?IS_LISTED_KIND(Kind) ->
            Callees = ?STORED(?STORE_CALLEES, St),
            case arc_rt_callees_ffi:is_listed(Id, Callees) of
                true -> St;
                false ->
                    set_stored(?STORE_CALLEES, St, arc_rt_callees_ffi:watch(Id, none, Callees))
            end;
        _ ->
            Was = case Cell of
                _ when ?IS_SHAPED(Cell) -> ?HELD_SHAPE(Cell);
                _ -> none
            end,
            Cell1 = setelement(?SOBJECT_KIND, 'arc@rt@obj':as_sobject(opened(Cell)),
                               ?WATCHEDOBJ),
            set_stored(?STORE_CALLEES, with_cells(St, arc_rt_arena_ffi:set(Id, Cell1, Cells)),
                       arc_rt_callees_ffi:watch(Id, Was, ?STORED(?STORE_CALLEES, St)))
    end.

%% false of one that was collected
is_watched(Id, St) ->
    case arc_rt_arena_ffi:probe(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, ?WATCHEDOBJ, _, _, _, _} -> true;
        _ -> arc_rt_callees_ffi:is_listed(Id, ?STORED(?STORE_CALLEES, St))
    end.

%% the object goes back to the shape it had, where it still fits that
watched_written(St, Id) when tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    {Shape, Callees} = arc_rt_callees_ffi:forget(Id, ?STORED(?STORE_CALLEES, St)),
    Cell = setelement(?SOBJECT_KIND, arena_get(Id, Cells), ?ORDINARY),
    set_stored(?STORE_CALLEES,
               with_cells(St, arc_rt_arena_ffi:set(Id, reshaped(Cell, Shape), Cells)), Callees).

%% the same for one of ?IS_LISTED_KIND, if anything was found through it
listed_written(St, Id) when tuple_size(St) =:= ?AGENT_SIZE ->
    Callees = ?STORED(?STORE_CALLEES, St),
    case arc_rt_callees_ffi:is_listed(Id, Callees) of
        true ->
            {_, Callees1} = arc_rt_callees_ffi:forget(Id, Callees),
            set_stored(?STORE_CALLEES, St, Callees1);
        false -> St
    end.

reshaped({?SOBJECT_TAG, _, Proto, Props, ?ELEMS_NONE, true} = Cell, {_, Offs} = Shape)
  when map_size(Props) =:= map_size(Offs) ->
    try
        Slots = [begin
                     {value, V} = as_assigned(Props, Id, ?KEY_TEXT(K)),
                     {Off, V}
                 end || {Id, {K, Off}} <- maps:to_list(Offs)],
        list_to_tuple([Shape, Proto | [V || {_, V} <- lists:sort(Slots)]])
    catch
        error:{badmatch, _} -> Cell
    end;
reshaped(Cell, _) -> Cell.

as_assigned(Props, Id, Text) ->
    case Props of
        #{Id := [V | Meta]} when ?IS_PLAIN_META(Meta) -> {value, V};
        #{Id := {Text, V, Meta}} when ?IS_PLAIN_META(Meta) -> {value, V};
        _ -> none
    end.

set_stored(Field, St, V) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_STORE, St, setelement(Field, element(?AGENT_STORE, St), V)).

box_get(St, Id) when ?IS_HANDLE(Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        ?STORE_FREE_CELL -> dangling(<<"box_get">>);
        {?SBOX_TAG, V} -> V
    end.

dangling(Who) ->
    erlang:error(#{gleam_error => panic, message =>
        <<Who/binary, ": dangling Handle (use-after-free)">>}).

throw(St, V) -> erlang:error(?JS_THROW(St, V)).

is_handle(V) -> ?IS_HANDLE(V).

%% a box is never a prototype or a global object, so nothing watches this write
box_set(St, Id, V) when ?IS_HANDLE(Id), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = arc_rt_arena_ffi:set(Id, {?SBOX_TAG, V}, element(?AGENT_CELLS, St)),
    with_cells(St, Cells).

with_cells(St, Cells) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_CELLS, St, Cells).
