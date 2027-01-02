%% The shapes of a saved engine. Erlang's own format writes a term out again wherever
%% it is pointed at, and a shape has the keys of the one it came from, while that one
%% has its offsets. So a shape goes in as the key it adds to which other, a step as
%% the id it leads to, and the offsets are left out. Those that no cell has are put to
%% rest, see arc_rt_shapes_ffi
-module(arc_rt_saved_shapes_ffi).
-export([packed/3, unpacked/2]).

-include("arc_rt_layout.hrl").

%% those of an engine with Cells, apart from what Start has the same
packed(Shapes, Start, Cells) ->
    Used = #{?SHAPE_ID(Cell) => [] || {_, Cell} <- Cells, ?IS_SHAPED(Cell)},
    Changed = [{Id, short_held(Id, Shape, #{Id => []}), short_steps(Shape, Shapes),
                element(?SHAPE_NAMES, Shape)}
               || Id := Was <- Start, Shape <- [map_get(Id, Shapes)], Shape =/= Was],
    New = lists:sort(maps:to_list(maps:without(maps:keys(Start), Shapes))),
    {Packed, _} = lists:mapfoldl(
        fun({Id, Shape}, Known) ->
            Keys = element(?SHAPE_KEYS, Shape),
            Shape1 = setelement(?SHAPE_KEYS, Shape, short_keys(Keys, Known)),
            Shape2 = setelement(?SHAPE_HELD, Shape1, short_held(Id, Shape, Used)),
            {{Id, setelement(?SHAPE_TRANSITIONS, Shape2, short_steps(Shape, Shapes))},
             maps:merge(#{Keys => Id}, Known)}
        end, #{}, New),
    {Changed, Packed}.

short_keys([Key | Rest], Known) when is_map_key(Rest, Known) -> {Key, map_get(Rest, Known)};
short_keys(Keys, _) -> Keys.

short_held(Id, Shape, Used) ->
    case element(?SHAPE_HELD, Shape) of
        {Id, _} when Id > ?BEFORE_LITERALS_SHAPE, not is_map_key(Id, Used) -> Id;
        Held ->
            case offsets(Id, Shape) of
                Held -> offsets;
                _ -> Held
            end
    end.

%% what objects hold of it, worked out from its keys
offsets(Id, Shape) -> arc_rt_shapes_ffi:held(setelement(?SHAPE_HELD, Shape, Id)).

short_steps(Shape, Shapes) ->
    maps:map(
        fun(_, To) when is_integer(To) -> To;
           (_, Held) ->
                Id = element(1, Held),
                case element(?SHAPE_HELD, map_get(Id, Shapes)) of
                    Held -> Id;
                    _ -> Held
                end
        end, element(?SHAPE_TRANSITIONS, Shape)).

%% and back, each shape and each key one term again
unpacked({Changed, Packed}, Start) ->
    Shapes = lists:foldl(
        fun({Id, Held, Steps, Names}, Acc) ->
            Shape = map_get(Id, Acc),
            Shape1 = setelement(?SHAPE_TRANSITIONS, setelement(?SHAPE_NAMES, Shape, Names), Steps),
            Acc#{Id := with_held(Id, Held, Shape1)}
        end, Start, Changed),
    {Shapes1, _} = lists:foldl(
        fun({Id, Shape}, {Acc, Known}) ->
            {Keys, Known1} = long_keys(element(?SHAPE_KEYS, Shape), Acc, Known),
            Shape1 = setelement(?SHAPE_KEYS, Shape, Keys),
            {Acc#{Id => with_held(Id, element(?SHAPE_HELD, Shape), Shape1)}, Known1}
        end, {Shapes, #{}}, Packed),
    lists:foldl(fun with_steps/2, Shapes1, [element(1, Shape) || Shape <- Changed ++ Packed]).

long_keys({Key, Id}, Shapes, Known) ->
    {Key1, Known1} = one_term(Key, Known),
    {[Key1 | element(?SHAPE_KEYS, map_get(Id, Shapes))], Known1};
long_keys(Keys, _, Known) -> lists:mapfoldl(fun one_term/2, Known, Keys).

one_term(Key, Known) ->
    case Known of
        #{Key := Same} -> {Same, Known};
        _ -> {Key, Known#{Key => Key}}
    end.

with_held(_, offsets, Shape) when is_tuple(element(?SHAPE_HELD, Shape)) -> Shape;
with_held(Id, offsets, Shape) -> setelement(?SHAPE_HELD, Shape, offsets(Id, Shape));
with_held(_, Held, Shape) -> setelement(?SHAPE_HELD, Shape, Held).

%% a step to a shape at rest stays an id
with_steps(Id, Shapes) ->
    Shape = map_get(Id, Shapes),
    Steps = maps:map(
        fun(_, To) when is_integer(To) -> element(?SHAPE_HELD, map_get(To, Shapes));
           (_, Held) -> Held
        end, element(?SHAPE_TRANSITIONS, Shape)),
    Shapes#{Id := setelement(?SHAPE_TRANSITIONS, Shape, Steps)}.
