%% A program makes many shapes that nothing has for long: one for each name on the
%% way to a big object, and those of objects that are gone. Such a shape is put to
%% rest: where its names go is let go of, which is most of what it takes up. It
%% keeps its id and its keys, so it is the same shape once it is met again
-module(arc_rt_shapes_ffi).
-export([rest/5, held/1, next/3, taken/3, opaque_head/1]).

-include("arc_rt_layout.hrl").

%% those from First on that no cell has. Cells below W are as Before has them, with
%% shapes from before First, save for the ones that differ
rest(Shapes, First, Cells, W, Before) ->
    Changed = [{?SHAPE_ID(Cell), []} || Id <- arc_rt_arena_ffi:diff_below(W, Before, Cells),
                                        Cell <- [arc_rt_arena_ffi:probe(Id, Cells)],
                                        ?IS_SHAPED(Cell)],
    Used = arc_rt_arena_ffi:fold(
        fun(Id, Cell, Acc) when Id >= W, ?IS_SHAPED(Cell),
                                not ?IN_MAP(?SHAPE_ID(Cell), Acc) ->
                Acc#{?SHAPE_ID(Cell) => []};
           (_, _, Acc) -> Acc
        end, maps:from_list(Changed), Cells),
    Idle = maps:filter(
        fun(Id, Shape) -> Id >= First andalso Id > ?BEFORE_LITERALS_SHAPE
                          andalso not ?IN_MAP(Id, Used)
                          andalso tuple_size(held_or_id(Shape)) =:= 2
        end, Shapes),
    maps:fold(fun(Id, Shape, Acc) -> without_offsets(Id, Shape, Idle, Acc) end, Shapes, Shapes).

%% that of a locked object stays
held_or_id(Shape) ->
    case element(?SHAPE_HELD, Shape) of
        Id when is_integer(Id) -> {Id};
        Held -> Held
    end.

without_offsets(Id, Shape, Idle, Shapes) ->
    Steps = element(?SHAPE_TRANSITIONS, Shape),
    Steps1 = maps:fold(fun(Step, {To, _}, Ids) when ?IN_MAP(To, Idle) -> Ids#{Step := To};
                          (_, _, Ids) -> Ids
                       end, Steps, Steps),
    Shape1 = setelement(?SHAPE_TRANSITIONS, Shape, Steps1),
    case Idle of
        #{Id := _} ->
            Shapes#{Id := setelement(?SHAPE_HELD, setelement(?SHAPE_NAMES, Shape1, ?NONE), Id)};
        _ when Shape1 =:= Shape -> Shapes;
        _ -> Shapes#{Id := Shape1}
    end.

%% what the objects of a shape hold of it
held(Shape) ->
    case element(?SHAPE_HELD, Shape) of
        Id when is_integer(Id) -> {Id, offsets(element(?SHAPE_KEYS, Shape), #{})};
        Held -> Held
    end.

opaque_head(What) -> ?OPAQUE_HELD(What).

%% the last key has the last slot
offsets([K | Keys], Offsets) -> offsets(Keys, Offsets#{?KEY_ID(K) => {K, length(Keys)}});
offsets([], Offsets) -> Offsets.

%% the shape a step is known to lead to, also when that is at rest, or miss
next(Shapes, Id, Step) ->
    case Shapes of
        #{Id := {?SHAPE_TAG, _, _, #{Step := To}, _, _, _}} when is_integer(To) ->
            held(map_get(To, Shapes));
        #{Id := {?SHAPE_TAG, _, _, #{Step := To}, _, _, _}} -> To;
        _ -> miss
    end.

%% the same for an object that gets it: not_taken, {taken, Held}, or when it was at
%% rest {woken, Held, Shapes}
taken(Shapes, Id, Step) ->
    case Shapes of
        #{Id := {?SHAPE_TAG, _, _, #{Step := To} = Steps, _, _, _} = Shape} when is_integer(To) ->
            Next = map_get(To, Shapes),
            Held = held(Next),
            {woken, Held, Shapes#{Id := setelement(?SHAPE_TRANSITIONS, Shape, Steps#{Step := Held}),
                                  To := setelement(?SHAPE_HELD, Next, Held)}};
        #{Id := {?SHAPE_TAG, _, _, #{Step := To}, _, _, _}} -> {taken, To};
        _ -> not_taken
    end.
