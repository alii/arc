%% §25.5.2 json text from a value, in one walk that adds to one binary. Values that
%% can run code when read, and objects out of the ordinary, go to json_write.gleam
%% one at a time, and the walk carries on after each of them
-module(arc_rt_json_write_ffi).
-export([root/4, walk/6, write_scalar/5, opened/4, key_of/1, shape_names/4, entered_as/4, depth/1,
         all_entries/2]).

-include("../arc_rt_layout.hrl").
-include("../arc_rt_wtf8.hrl").

-compile({inline, [key_text/1, items_of/3, elems/2, listed/1]}).

-define(GENERAL, 'arc@rt@builtins@json_write').
-define(IS_LEFT_OUT(V),
        (V =:= undefined orelse (tuple_size(V) =:= 3 andalso element(1, V) =:= ?KEY_SYMBOL))).
%% an object, or what goes to special/7
-define(IS_HELD(V),
        (?IS_HANDLE(V) orelse (is_tuple(V) andalso element(1, V) =:= js_bigint)
         orelse V =:= json_get orelse V =:= js_tdz)).

%% json_write.gleam's Writer
-record(writer, {replacer, gap, caller}).
%% its State. Round goes up when code has run, since that can have changed anything.
%% Plans holds how the objects of a shape are written, {Round, Proto, Names, Picked},
%% the last round in which nothing that a prototype leads to had a toJSON, and many
%% if more objects of a shape are to be expected
-record(state, {st, plans, round}).

-define(CELL(Id, State), arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, (State)#state.st))).
%% names have a line to themselves, whose length tells how deep they are
-define(NAMES_ALL(Cx), (not is_tuple((Cx)#writer.replacer) orelse
                        element(1, (Cx)#writer.replacer) =/= only)).
-define(PLAN_KEY(Shape, Line), (case Line of <<>> -> Shape; _ -> [Shape | byte_size(Line)] end)).
%% no shape has the id of an object
-define(PROTO_KEY(Proto), (case Proto of {?SOME, ProtoId} -> ProtoId; _ -> none end)).
%% after the value of a member. what has run may have changed the object, and then
%% the members that are left are read one by one. so are those of a list, as they can
%% now be inherited
-define(GOES_ON(Cx, Seen, State, State1),
        ((State1)#state.round =:= (State)#state.round
         orelse (Cx)#writer.replacer =:= all
         andalso ?CELL(hd(Seen), State) =:= ?CELL(hd(Seen), State1))).

%% between two properties or items, before any code has run
-define(RAN_NOTHING(Watch, State, State1),
        Watch =:= none, (State1)#state.round =:= (State)#state.round).

%% Acc with what goes before a value: Before, which is a bracket or comma, and the
%% Name. That is {Text, Key} with the text as it is written, line and colon included,
%% or for an object without a shape only the key, and for an array the index. For the
%% whole value Before is root and Name {root, V}
-define(OPENED(Acc, Before, Name, Line),
        (case Name of
             _ when is_integer(Name) -> <<Acc/binary, Before, Line/binary>>;
             {Written, _} when is_binary(Written) -> <<Acc/binary, Before, Written/binary>>;
             _ when Before =:= root -> Acc;
             _ ->
                 Acc0 = named(Acc, Before, Name, Line),
                 case Line of
                     <<>> -> <<Acc0/binary, $:>>;
                     _ -> <<Acc0/binary, ": ">>
                 end
         end)).

%% these two are for json_write.gleam, with no mark for a value that's not in an
%% object. the compiler makes quicker code for a binary that it knows to be one
%% everywhere, so a text that comes from there is checked for that
opened(Acc, <<Before>>, Name, Line) when is_binary(Acc), is_binary(Line) ->
    ?OPENED(Acc, Before, Name, Line);
opened(Acc, <<>>, _, _) -> Acc.

write_scalar(Acc, <<Before>>, Name, Line, V) when is_binary(Acc), is_binary(Line) ->
    scalar(V, Acc, Before, Name, Line);
write_scalar(_, <<>>, _, _, V) -> lone_scalar(V).

%% up to the colon
named(Acc, Before, Key, Line) ->
    Text = key_text(Key),
    case clean_key(Text, 0) of
        true -> <<Acc/binary, Before, Line/binary, $", Text/binary, $">>;
        P -> <<Acc/binary, Before, Line/binary, (escaped_key(Text, P))/binary>>
    end.

key_of(I) when is_integer(I) -> {?KEY_INDEX, I};
key_of({Written, Key}) when is_binary(Written) -> Key;
key_of(Key) -> Key.

key_text({?KEY_INDEX, I}) -> integer_to_binary(I);
key_text(K) -> ?KEY_TEXT(K).

%% Acc with a string, number, boolean or null after what goes before it
scalar(V, Acc, Before, Name, Line) ->
    case Name of
        {Written, _} when is_binary(Written) -> scalar(V, Acc, Before, Written);
        _ when is_integer(Name) -> scalar(V, Acc, Before, Line);
        _ when Line =:= <<>> -> scalar(V, named(Acc, Before, Name, Line), $:, <<>>);
        _ -> scalar(V, named(Acc, Before, Name, Line), $:, <<" ">>)
    end.

scalar(S, Acc, Before, Written) when is_binary(S) -> quoted(S, Acc, Before, Written);
scalar(N, Acc, Before, Written) when is_integer(N) ->
    <<Acc/binary, Before, Written/binary, (integer_to_binary(N))/binary>>;
scalar(true, Acc, Before, Written) -> <<Acc/binary, Before, Written/binary, "true">>;
scalar(false, Acc, Before, Written) -> <<Acc/binary, Before, Written/binary, "false">>;
scalar(F, Acc, Before, Written) when is_float(F) ->
    <<Acc/binary, Before, Written/binary, (arc_rt_val_ffi:js_format_float(F))/binary>>;
scalar({?STR_TAG, _, _, {half, _}} = S, Acc, Before, Written) ->
    <<Acc/binary, Before, Written/binary, (lone_scalar(S))/binary>>;
scalar({?STR_TAG, S, _, _}, Acc, Before, Written) -> quoted(S, Acc, Before, Written);
scalar(V, Acc, Before, Written) when V =:= null; V =:= js_nan; ?IS_INF(V) ->
    <<Acc/binary, Before, Written/binary, "null">>.

quoted(S, Acc, Before, Written) ->
    case clean(S, 0) of
        true -> <<Acc/binary, Before, Written/binary, $", S/binary, $">>;
        P -> escaped_from(S, P, <<Acc/binary, Before, Written/binary, $">>)
    end.

lone_scalar({?STR_TAG, S, _, {half, _}}) -> with_escaped_halves(lone_scalar(S));
lone_scalar({?STR_TAG, S, _, _}) -> lone_scalar(S);
lone_scalar(S) when is_binary(S) ->
    case clean(S, 0) of
        true -> <<$", S/binary, $">>;
        P -> escaped_from(S, P, <<$">>)
    end;
lone_scalar(N) when is_integer(N) -> integer_to_binary(N);
lone_scalar(V) ->
    <<_, Text/binary>> = scalar(V, <<>>, $,, <<>>),
    binary:copy(Text).

-define(SAFE(C), (C =/= $" andalso C =/= $\\ andalso C >= 16#20)).

%% true, or where the first character to escape is
clean(<<A, B, C, D, Rest/binary>>, P) when ?SAFE(A), ?SAFE(B), ?SAFE(C), ?SAFE(D) ->
    clean(Rest, P + 4);
clean(<<A, Rest/binary>>, P) when ?SAFE(A) -> clean(Rest, P + 1);
clean(<<>>, _) -> true;
clean(_, P) -> P.

%% the same for a key, which has no index to tell whether there can be half a surrogate
%% pair in it
clean_key(<<A, B, C, D, Rest/binary>>, P)
  when ?SAFE(A), ?SAFE(B), ?SAFE(C), ?SAFE(D),
       A =/= 16#ED, B =/= 16#ED, C =/= 16#ED, D =/= 16#ED ->
    clean_key(Rest, P + 4);
clean_key(<<16#ED, C, _, Rest/binary>>, P) when C < 16#A0 -> clean_key(Rest, P + 3);
clean_key(<<C, Rest/binary>>, P) when ?SAFE(C), C =/= 16#ED -> clean_key(Rest, P + 1);
clean_key(<<>>, _) -> true;
clean_key(_, P) -> P.

escaped_key(Text, P) -> with_escaped_halves(escaped_from(Text, P, <<$">>)).

with_escaped_halves(Text) ->
    with_escaped_halves(Text, 0, arc_rt_wtf8_ffi:half_at(Text, 0), <<>>).

with_escaped_halves(Text, 0, none, _) -> Text;
with_escaped_halves(Text, From, none, Acc) ->
    <<Acc/binary, (binary_part(Text, From, byte_size(Text) - From))/binary>>;
with_escaped_halves(Text, From, At, Acc) ->
    <<_:From/binary, Before:(At - From)/binary, ?HALF(Hi, Lo), _/binary>> = Text,
    Past = At + 3,
    with_escaped_halves(Text, Past, arc_rt_wtf8_ffi:half_at(Text, Past),
                        <<Acc/binary, Before/binary, "\\ud", (hexc(Hi bsr 2)),
                          (hexc((Hi band 3) bsl 2 bor (Lo bsr 4))), (hexc(Lo band 15))>>).

escaped_from(Bin, P, Acc) ->
    <<_:P/binary, Rest/binary>> = Bin,
    escaped(Rest, Bin, 0, P, Acc).

%% Acc with the text from Start on, escaped, and the closing quote. Before P, where
%% the match is, nothing needs escaping
escaped(<<A, B, C, D, R/binary>>, Bin, Start, P, Acc)
  when ?SAFE(A), ?SAFE(B), ?SAFE(C), ?SAFE(D) ->
    escaped(R, Bin, Start, P + 4, Acc);
escaped(<<C, R/binary>>, Bin, Start, P, Acc) when ?SAFE(C) ->
    escaped(R, Bin, Start, P + 1, Acc);
escaped(<<C, R/binary>>, Bin, Start, P, Acc) ->
    Part = binary_part(Bin, Start, P - Start),
    Acc1 = case C of
        $" -> <<Acc/binary, Part/binary, $\\, $">>;
        $\\ -> <<Acc/binary, Part/binary, $\\, $\\>>;
        $\b -> <<Acc/binary, Part/binary, $\\, $b>>;
        $\t -> <<Acc/binary, Part/binary, $\\, $t>>;
        $\n -> <<Acc/binary, Part/binary, $\\, $n>>;
        $\f -> <<Acc/binary, Part/binary, $\\, $f>>;
        $\r -> <<Acc/binary, Part/binary, $\\, $r>>;
        _ -> <<Acc/binary, Part/binary, "\\u00", (hexc(C bsr 4)), (hexc(C band 15))>>
    end,
    escaped(R, Bin, P + 1, P + 1, Acc1);
escaped(<<>>, _, P, P, Acc) -> <<Acc/binary, $">>;
escaped(<<>>, Bin, Start, P, Acc) ->
    Part = binary_part(Bin, Start, P - Start),
    <<Acc/binary, Part/binary, $">>.

hexc(N) when N < 10 -> $0 + N;
hexc(N) -> $a + N - 10.

%% writes a whole value, or nothing for one that is left out
root(State, Cx, Line, V) when is_binary(Line) ->
    case V of
        _ when ?IS_HANDLE(V) ->
            object(?CELL(V, State), V, Cx, Line, [], <<>>, State, root, {root, V});
        _ when ?IS_HELD(V) -> ?GENERAL:write_root(State, Cx, Line, V);
        _ when ?IS_LEFT_OUT(V) -> {<<>>, State};
        _ -> {lone_scalar(V), State}
    end.

%% writes an object that has had its toJSON called if it has one. Line starts the line
%% it is on, and is empty with no gap. Seen has the object itself on top
walk(State, Cx, Line, Seen, H, Acc) when is_binary(Acc), is_binary(Line) ->
    case ?CELL(H, State) of
        Cell when ?IS_SHAPED(Cell) ->
            {Shape, Offs} = {?SHAPE_ID(Cell), ?OFFSETS(Cell)},
            Proto = ?SHAPED_PROTO(Cell),
            case planned(?PLAN_KEY(Shape, Line), Offs, Proto, Cx, Line, State, unknown, none) of
                special -> ?GENERAL:write_generally(State, Cx, Line, Seen, H, Acc);
                {Names, Picked, State1} ->
                    members(Names, values(Picked, Cell), Cx, deeper(Line, Cx), ended(Line, $}),
                            Seen, Acc, State1, ${)
            end;
        {?SOBJECT_TAG, Kind, Proto, Props, Els, _} when ?IS_PLAIN_KIND(Kind) ->
            case entries(Props, Els, Proto, Cx, State) of
                special -> ?GENERAL:write_generally(State, Cx, Line, Seen, H, Acc);
                Entries -> unshaped(Entries, Cx, Line, Seen, Acc, State)
            end;
        {?SARRAY_TAG, _, _} = Cell ->
            case items_of(Cell, H, State) of
                special -> ?GENERAL:write_generally(State, Cx, Line, Seen, H, Acc);
                Items -> array(Items, Cx, Line, Seen, Acc, State)
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _} = Cell ->
            case items_of(Cell, H, State) of
                special -> ?GENERAL:write_generally(State, Cx, Line, Seen, H, Acc);
                Items -> array(Items, Cx, Line, Seen, Acc, State)
            end;
        _ -> ?GENERAL:write_generally(State, Cx, Line, Seen, H, Acc)
    end.

%% writes an object held by another as Name, with Before and the name in front of it.
%% Acc comes back as it was for one that is left out
object(Cell, Id, Cx, Line, Seen, Acc, #state{plans = Plans, round = Round} = State, Before, Name)
  when ?IS_SHAPED(Cell) ->
    {Shape, Offs} = {?SHAPE_ID(Cell), ?OFFSETS(Cell)},
    Proto = ?SHAPED_PROTO(Cell),
    PlanKey = ?PLAN_KEY(Shape, Line),
    case Plans of
        #{PlanKey := {Round, Proto, Names, Picked}} ->
            Seen1 = entered(Id, Name, Seen, State),
            Values = case Picked of
                all -> ?SLOT_VALUES(Cell);
                _ -> values(Picked, Cell)
            end,
            members(Names, Values, Cx, deeper(Line, Cx), ended(Line, $}), Seen1,
                    ?OPENED(Acc, Before, Name, Line), State, ${);
        _ ->
            Plan = case is_map_key(?KEY_ID(?TO_JSON_KEY), Offs) orelse leads_to_json(Proto, State) of
                true -> special;
                % the whole value, which is hardly ever of the same shape as a part
                false when Seen =:= [] -> keys(Offs, Proto, Cx, State);
                false -> planned(PlanKey, Offs, Proto, Cx, Line, State, Round, Name)
            end,
            case Plan of
                special -> special(Cx, Line, Seen, Acc, State, Before, Name);
                {Names, Picked, State1} ->
                    members(Names, values(Picked, Cell), Cx, deeper(Line, Cx), ended(Line, $}),
                            entered(Id, Name, Seen, State), ?OPENED(Acc, Before, Name, Line),
                            State1, ${)
            end
    end;
object({?SARRAY_TAG, _, Proto} = Cell, Id, Cx, Line, Seen, Acc,
       #state{plans = Plans, round = Round} = State, Before, Name) ->
    ProtoKey = ?PROTO_KEY(Proto),
    case Plans of
        #{ProtoKey := Round} ->
            case items_of(Cell, Id, State) of
                special -> special(Cx, Line, Seen, Acc, State, Before, Name);
                Items ->
                    array(Items, Cx, Line, entered(Id, Name, Seen, State),
                          ?OPENED(Acc, Before, Name, Line), State)
            end;
        _ ->
            case leads_to_json(Proto, State) of
                true -> special(Cx, Line, Seen, Acc, State, Before, Name);
                false ->
                    State1 = State#state{plans = Plans#{ProtoKey => Round}},
                    object(Cell, Id, Cx, Line, Seen, Acc, State1, Before, Name)
            end
    end;
object({?SOBJECT_TAG, {?DATEOBJ_TAG, Time}, {?SOME, Proto}, Props, ?ELEMS_NONE, _}, _, Cx, Line,
       Seen, Acc, State, Before, Name) when map_size(Props) =:= 0 ->
    case dates(Proto, State) of
        special -> special(Cx, Line, Seen, Acc, State, Before, Name);
        State1 ->
            Acc1 = ?OPENED(Acc, Before, Name, Line),
            case is_integer(Time) of
                true ->
                    Text = 'arc@rt@builtins@date':iso_text(Time),
                    {<<Acc1/binary, $", Text/binary, $">>, State1};
                false -> {<<Acc1/binary, "null">>, State1}
            end
    end;
object({?SOBJECT_TAG, Kind, Proto, Props, Els, _} = Cell, Id, Cx, Line, Seen, Acc,
       #state{plans = Plans, round = Round} = State, Before, Name) ->
    ProtoKey = ?PROTO_KEY(Proto),
    case Plans of
        _ when is_map_key(?KEY_ID(?TO_JSON_KEY), Props) ->
            special(Cx, Line, Seen, Acc, State, Before, Name);
        #{ProtoKey := Round} ->
            case Kind of
                {?ARRAYOBJ_TAG, _} ->
                    case items_of(Cell, Id, State) of
                        special -> special(Cx, Line, Seen, Acc, State, Before, Name);
                        Items ->
                            array(Items, Cx, Line, entered(Id, Name, Seen, State),
                                  ?OPENED(Acc, Before, Name, Line), State)
                    end;
                _ when ?IS_PLAIN_KIND(Kind) ->
                    case entries(Props, Els, Proto, Cx, State) of
                        special -> special(Cx, Line, Seen, Acc, State, Before, Name);
                        Entries ->
                            unshaped(Entries, Cx, Line, entered(Id, Name, Seen, State),
                                     ?OPENED(Acc, Before, Name, Line), State)
                    end;
                _ when ?IS_FUNCTION_KIND(Kind), is_integer(Name) ->
                    {<<Acc/binary, Before, Line/binary, "null">>, State};
                _ when ?IS_FUNCTION_KIND(Kind) -> {Acc, State};
                _ -> special(Cx, Line, Seen, Acc, State, Before, Name)
            end;
        _ ->
            case leads_to_json(Proto, State) of
                true -> special(Cx, Line, Seen, Acc, State, Before, Name);
                false ->
                    State1 = State#state{plans = Plans#{ProtoKey => Round}},
                    object(Cell, Id, Cx, Line, Seen, Acc, State1, Before, Name)
            end
    end;
%% a function of the program's own without properties
object({?SCLOSURE_TAG, _, _, _, _} = Cell, Id, Cx, Line, Seen, Acc,
       #state{plans = Plans, round = Round} = State, Before, Name) ->
    Proto = ?PROTO_OF(Cell),
    ProtoKey = ?PROTO_KEY(Proto),
    case Plans of
        #{ProtoKey := Round} when is_integer(Name) ->
            {<<Acc/binary, Before, Line/binary, "null">>, State};
        #{ProtoKey := Round} -> {Acc, State};
        _ ->
            case leads_to_json(Proto, State) of
                true -> special(Cx, Line, Seen, Acc, State, Before, Name);
                false ->
                    State1 = State#state{plans = Plans#{ProtoKey => Round}},
                    object(Cell, Id, Cx, Line, Seen, Acc, State1, Before, Name)
            end
    end;
object(Cell, Id, Cx, Line, Seen, Acc, State, Before, Name)
  when element(1, Cell) =:= ?STYPEDARRAY_TAG ->
    case arc_rt_typed_elements_ffi:as_items(State#state.st, Id, Cell) of
        Cell -> special(Cx, Line, Seen, Acc, State, Before, Name);
        Items -> object(Items, Id, Cx, Line, Seen, Acc, State, Before, Name)
    end;
object(_, _, Cx, Line, Seen, Acc, State, Before, Name) ->
    special(Cx, Line, Seen, Acc, State, Before, Name).

%% State if a date's toJSON is known to give its ISO text in this round, else special
dates(Proto, #state{st = St, plans = Plans, round = Round} = State) ->
    case Plans of
        #{dates := {Round, Proto}} -> State;
        _ ->
            case element(?BUILTINPAIR_PROTOTYPE, element(?REALM_DATE, element(?AGENT_REALM, St)))
                 =:= Proto andalso 'arc@rt@builtins@date':json_is_iso_text(St) of
                true -> State#state{plans = Plans#{dates => {Round, Proto}}};
                false -> special
            end
    end.

leads_to_json(Proto, #state{st = St, plans = Plans, round = Round}) ->
    ProtoKey = ?PROTO_KEY(Proto),
    case Plans of
        #{ProtoKey := Round} -> false;
        _ -> has_to_json(element(?AGENT_CELLS, St), Proto, ?MAX_PROTO_HOPS)
    end.

%% true too when it takes running code to tell
has_to_json(_, ?NONE, _) -> false;
has_to_json(Cells, {?SOME, Id}, Hops) when Hops > 0 ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, _, _}
          when not is_map_key(?KEY_ID(?TO_JSON_KEY), Props),
               (?IS_PLAIN_KIND(Kind) orelse ?IS_FUNCTION_KIND(Kind)
                orelse element(1, Kind) =:= ?ARRAYOBJ_TAG) ->
            has_to_json(Cells, Proto, Hops - 1);
        Cell when ?IS_SHAPED(Cell), not is_map_key(?KEY_ID(?TO_JSON_KEY), ?OFFSETS(Cell)) ->
            has_to_json(Cells, ?SHAPED_PROTO(Cell), Hops - 1);
        {?SARRAY_TAG, _, Proto} -> has_to_json(Cells, Proto, Hops - 1);
        {?SCLOSURE_TAG, _, _, _, _} = Cell -> has_to_json(Cells, ?PROTO_OF(Cell), Hops - 1);
        _ -> true
    end;
has_to_json(_, _, _) -> true.

%% the names of a shape's properties, and which slots they're for. They get made ready
%% to write for the second object, as many shapes have just one, or for the first if
%% it's in an array or comes after one that was, as there are often more of those.
%% Round is unknown if it isn't known what Proto leads to
planned(PlanKey, Offs, Proto, Cx, Line, #state{plans = Plans} = State, Round, Name) ->
    case Plans of
        #{PlanKey := {_, _, Names, Picked}} when Round =:= unknown, ?NAMES_ALL(Cx) ->
            {Names, Picked, State};
        #{PlanKey := {_, _, Names, Picked}} when ?NAMES_ALL(Cx) ->
            {Names, Picked, State#state{plans = Plans#{PlanKey => {Round, Proto, Names, Picked}}}};
        _ ->
            Known = case Round of
                unknown -> Plans;
                _ -> Plans#{?PROTO_KEY(Proto) => Round}
            end,
            case keys(Offs, Proto, Cx, State) of
                special -> special;
                {Keys, Picked, _} when is_integer(Name); is_map_key(PlanKey, Plans);
                                    is_map_key(many, Plans) ->
                    Line1 = deeper(Line, Cx),
                    Names = [name(K, Line1) || K <- Keys],
                    Plan = {Round, Proto, Names, Picked},
                    {Names, Picked, State#state{plans = Known#{PlanKey => Plan, many => true}}};
                {Keys, Picked, _} ->
                    {Keys, Picked, State#state{plans = Known#{PlanKey => once}}}
            end
    end.

%% for a list of names that also depends on what the prototypes have
keys(Offs, Proto, Cx, State) ->
    case Cx#writer.replacer of
        {only, Pick} ->
            Found = [{K, picked_slot(K, Offs, Proto, State)} || K <- Pick],
            case lists:keymember(special, 2, Found) of
                true -> special;
                false ->
                    {Keys, Picked} = lists:unzip([Slot || {_, Off} = Slot <- Found, is_integer(Off)]),
                    {Keys, Picked, State}
            end;
        _ ->
            Slots = lists:keysort(2, maps:values(Offs)),
            case all_named(Slots) of
                special ->
                    Named = [Slot || {{?KEY_NAMED, _, _}, _} = Slot <- Slots],
                    {Keys, Picked} = lists:unzip(Named),
                    {Keys, Picked, State};
                Keys -> {Keys, all, State}
            end
    end.

%% the keys, or special when one is a symbol or private
all_named([{{?KEY_NAMED, _, _} = K, _} | Slots]) ->
    case all_named(Slots) of
        special -> special;
        Keys -> [K | Keys]
    end;
all_named([]) -> [];
all_named(_) -> special.

name(K, Line) ->
    Text = key_text(K),
    Quoted = case clean_key(Text, 0) of
        true -> <<$", Text/binary, $">>;
        P -> escaped_key(Text, P)
    end,
    case Line of
        <<>> -> {<<Quoted:(byte_size(Quoted))/binary, $:>>, K};
        _ -> {<<Line:(byte_size(Line))/binary, Quoted/binary, ": ">>, K}
    end.

values(all, Cell) -> ?SLOT_VALUES(Cell);
values(Picked, Cell) -> [?SLOT_AT(Cell, Off) || Off <- Picked].

%% for json_write.gleam to go through an object by
shape_names(#state{st = St} = State, Cx, Line, Id) when is_binary(Line) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            {Shape, Offs} = {?SHAPE_ID(Cell), ?OFFSETS(Cell)},
            {Names, _, State1} =
                planned(?PLAN_KEY(Shape, Line), Offs, ?SHAPED_PROTO(Cell), Cx, Line, State,
                        unknown, none),
            {ok, {Names, State1}};
        _ -> {error, nil}
    end.

picked_slot(K, Offs, Proto, State) ->
    case Offs of
        #{?KEY_ID(K) := {K, Off}} -> Off;
        _ -> not_own(K, Proto, State)
    end.

%% none for a name to leave out. a list may name what only a prototype has
not_own(K, Proto, #state{st = St, round = 0}) ->
    case is_inherited(K, Proto, element(?AGENT_CELLS, St)) of
        true -> special;
        false -> none
    end;
not_own(_, _, _) -> special.

is_inherited(_, ?NONE, _) -> false;
is_inherited(K, {?SOME, Id}, Cells) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, ?ELEMS_NONE, _} when ?IS_PLAIN_KIND(Kind) ->
            arc_rt_prop_map_ffi:has_key(Props, K) orelse is_inherited(K, Proto, Cells);
        _ -> true
    end.

%% the keys and the values of the properties that are written, in order
entries(Props, Els, Proto, Cx, State) ->
    case Cx#writer.replacer of
        {only, Pick} ->
            Found = [picked_entry(K, Props, Els, Proto, State) || K <- Pick],
            case lists:member(special, Found) of
                true -> special;
                false -> lists:unzip([Entry || {_, _} = Entry <- Found])
            end;
        _ -> all_entries(Props, Els)
    end.

picked_entry({?KEY_INDEX, I} = K, Props, Els, Proto, State) when Els =/= ?ELEMS_NONE ->
    case ?ELEM_AT(Els, I) of
        ?ELEMS_HOLE -> picked_entry(K, Props, ?ELEMS_NONE, Proto, State);
        V -> {K, V}
    end;
picked_entry(K, Props, _, Proto, State) ->
    case arc_rt_prop_map_ffi:data_value(Props, K) of
        {?SOME, V} -> {K, V};
        ?NONE ->
            case arc_rt_prop_map_ffi:has_key(Props, K) of
                true -> {K, json_get};
                false -> not_own(K, Proto, State)
            end
    end.

%% a getter with a number for a name is in Props
all_entries(Props, Els) ->
    case arc_rt_in_order_ffi:foldr(fun plain_entry/3, [[]], Props) of
        [Names | Values] when Els =:= ?ELEMS_NONE -> {Names, Values};
        [Names | Values] -> numbered_first(Els, [], Names, Values);
        {Names, Values, Numbered} -> numbered_first(Els, Numbered, Names, Values)
    end.

numbered_first(Els, Numbered, Names, Values) ->
    First = [{{?KEY_INDEX, I}, V} || {I, V} <- arc_rt_elements_ffi:numbered(Els)] ++ Numbered,
    {Indices, Firsts} = lists:unzip(lists:keysort(1, First)),
    {Indices ++ Names, Firsts ++ Values}.

%% json_get for a getter, which is no value and so goes to special/7
plain_entry(_, {?MOVED, Slot, _, Entry}, Acc) -> plain_entry(Slot, Entry, Acc);
plain_entry(Slot, _, Acc) when ?IS_PRIVATE_SLOT(Slot); ?IS_SYMBOL_SLOT(Slot) -> Acc;
plain_entry(Slot, [V | Meta], Acc) ->
    entry(Slot, arc_bytecode_key_ffi:spelled(Slot), V, ?IS_ENUMERABLE(Meta), Acc);
plain_entry(Slot, {Text, V, Meta}, Acc) -> entry(Slot, Text, V, ?IS_ENUMERABLE(Meta), Acc);
plain_entry(Slot, {Text, Accessor}, Acc) ->
    entry(Slot, Text, json_get, element(?ACCESSORPROPERTY_ENUMERABLE, Accessor), Acc).

entry(_, _, _, false, Acc) -> Acc;
entry(Slot, Text, V, true, [Names | Values]) when Slot >= 0 ->
    [[{?KEY_NAMED, Slot, Text} | Names], V | Values];
entry(Slot, Text, V, true, {Names, Values, Numbered}) when Slot >= 0 ->
    {[{?KEY_NAMED, Slot, Text} | Names], [V | Values], Numbered};
entry(Slot, Text, V, true, [Names | Values]) -> entry(Slot, Text, V, true, {Names, Values, []});
entry(Slot, _, V, true, {Names, Values, Numbered}) ->
    {Names, Values, [{{?KEY_INDEX, -1 - Slot}, V} | Numbered]}.

unshaped({Names, Values}, Cx, Line, Seen, Acc, State) ->
    members(Names, Values, Cx, deeper(Line, Cx), ended(Line, $}), Seen, Acc, State, ${).

array([], _, _, _, Acc, State) -> {<<Acc/binary, "[]">>, State};
array(Items, Cx, Line, Seen, Acc, State) when Line =:= <<>> ->
    items(Items, Cx, <<>>, <<"]">>, Seen, Acc, State, $[, 0, none);
array(Items, Cx, Line, Seen, Acc, State) ->
    items(Items, Cx, deeper(Line, Cx), ended(Line, $]), Seen, Acc, State, $[, 0, none).

%% special if an item isn't there, as a prototype may have one, or the array itself one
%% that isn't plain data
items_of(Cell, Id, #state{st = St}) ->
    Items = case Cell of
        {?SARRAY_TAG, Slots, _} -> elems({?ELEMS_DENSE, Slots}, ?ITEM_COUNT(Slots));
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, Els, _} -> elems(Els, Len)
    end,
    case Items of
        special -> listed(arc_rt_elements_ffi:arg_list(St, Id));
        _ -> Items
    end.

elems(_, 0) -> [];
elems({?ELEMS_DENSE, A}, Len) -> listed(arc_tree_array_ffi:dense_list(A, Len));
elems({?ELEMS_SHIFTED, Off, A}, Len) -> listed(arc_tree_array_ffi:range_list(A, Off, Len));
elems(_, _) -> special.

listed({?SOME, Items}) -> Items;
listed(?NONE) -> special.

deeper(<<>>, _) -> <<>>;
deeper(Line, Cx) -> <<Line:(byte_size(Line))/binary, (Cx#writer.gap)/binary>>.

ended(<<>>, $}) -> <<"}">>;
ended(Line, Bracket) -> <<Line:(byte_size(Line))/binary, Bracket>>.

%% Before is the bracket until something has been written, then the comma, and End
%% closes the object. Watch is for what the code that runs leaves behind, and none
%% before there has been any
members(Names, Values, Cx, Line, End, Seen, Acc, State, Before) ->
    members(Names, Values, Cx, Line, End, Seen, Acc, State, Before, none).

members([_ | _], _, _, _, _, _, Acc, #state{st = St}, _, _) when byte_size(Acc) > ?MAX_STRING_BYTES ->
    ?GENERAL:throw_too_long(St);
members([Name | Names], [V | Values], Cx, Line, End, Seen, Acc, State, Before, Watch) ->
    case V of
        _ when ?IS_HELD(V) ->
            {Acc1, State1} = case V of
                _ when ?IS_HANDLE(V) ->
                    object(?CELL(V, State), V, Cx, Line, Seen, Acc, State, Before, Name);
                _ -> special(Cx, Line, Seen, Acc, State, Before, Name)
            end,
            true = is_binary(Acc1),
            Before1 = case byte_size(Acc) of
                Size when Size =:= byte_size(Acc1) -> Before;
                _ -> $,
            end,
            case ?GOES_ON(Cx, Seen, State, State1) of
                true when ?RAN_NOTHING(Watch, State, State1) ->
                    members(Names, Values, Cx, Line, End, Seen, Acc1, State1, Before1, none);
                true ->
                    {Watch1, State2} = tidied(Watch, State, State1),
                    members(Names, Values, Cx, Line, End, Seen, Acc1, State2, Before1, Watch1);
                false ->
                    Left = names_after(Name, Names, Cx),
                    ?GENERAL:write_members(State1, Cx, Line, Seen, hd(Seen), Left,
                                           <<Before1>>, End, Acc1)
            end;
        _ when ?IS_LEFT_OUT(V) ->
            members(Names, Values, Cx, Line, End, Seen, Acc, State, Before, Watch);
        _ ->
            Acc1 = case Name of
                {Written, _} when is_binary(Written) -> scalar(V, Acc, Before, Written);
                _ -> scalar(V, Acc, Before, Name, Line)
            end,
            members(Names, Values, Cx, Line, End, Seen, Acc1, State, $,, Watch)
    end;
members([], [], _, _, _, _, Acc, State, ${, _) -> {<<Acc/binary, "{}">>, State};
members([], [], _, _, End, _, Acc, State, _, _) -> {<<Acc/binary, End/binary>>, State}.

%% between two properties or items
tidied(none, #state{st = Before}, State) -> tidied('arc@rt@gc':watch(Before), State);
tidied(Watch, _, State) -> tidied(Watch, State).

%% the objects in Seen were all there before the watch began
tidied(Watch, #state{st = St} = State) ->
    {Watch1, St1} = arc_rt_gc_ffi:between_calls(St, Watch, [], 0),
    {Watch1, State#state{st = St1}}.

%% those of a list that the object didn't have are not in Names
names_after(Name, Names, #writer{replacer = Replacer}) ->
    case Replacer of
        {only, Pick} -> tl(lists:dropwhile(fun(K) -> K =/= key_of(Name) end, Pick));
        _ -> Names
    end.

%% I is where the next item is
items([_ | _], _, _, _, _, Acc, #state{st = St}, _, _, _) when byte_size(Acc) > ?MAX_STRING_BYTES ->
    ?GENERAL:throw_too_long(St);
items([V | Items], Cx, Line, End, Seen, Acc, State, Before, I, Watch) when ?IS_INT(V) ->
    Acc1 = <<Acc/binary, Before, Line/binary, (integer_to_binary(V))/binary>>,
    items(Items, Cx, Line, End, Seen, Acc1, State, $,, I + 1, Watch);
items([V | Items], Cx, Line, End, Seen, Acc, State, Before, I, Watch) ->
    case V of
        _ when ?IS_HELD(V) ->
            {Acc1, State1} = case V of
                _ when ?IS_HANDLE(V) ->
                    object(?CELL(V, State), V, Cx, Line, Seen, Acc, State, Before, I);
                _ -> special(Cx, Line, Seen, Acc, State, Before, I)
            end,
            true = is_binary(Acc1),
            case ?GOES_ON(Cx, Seen, State, State1) of
                true when ?RAN_NOTHING(Watch, State, State1) ->
                    items(Items, Cx, Line, End, Seen, Acc1, State1, $,, I + 1, none);
                true ->
                    {Watch1, State2} = tidied(Watch, State, State1),
                    items(Items, Cx, Line, End, Seen, Acc1, State2, $,, I + 1, Watch1);
                false ->
                    ?GENERAL:write_items(State1, Cx, Line, Seen, hd(Seen), I + 1,
                                         I + 1 + length(Items), End, Acc1)
            end;
        _ when ?IS_LEFT_OUT(V) ->
            Acc1 = <<Acc/binary, Before, Line/binary, "null">>,
            items(Items, Cx, Line, End, Seen, Acc1, State, $,, I + 1, Watch);
        _ ->
            Acc1 = scalar(V, Acc, Before, Line),
            items(Items, Cx, Line, End, Seen, Acc1, State, $,, I + 1, Watch)
    end;
items([], _, _, End, _, Acc, State, _, _, _) -> {<<Acc/binary, End/binary>>, State}.

special(Cx, Line, _, _, State, root, {root, V}) -> ?GENERAL:write_root(State, Cx, Line, V);
special(Cx, Line, Seen, Acc, State, Before, Name) ->
    ?GENERAL:write_property(State, Cx, Line, Seen, hd(Seen), Name, <<Before>>, Acc).

%% Seen with one more object. it holds the objects being written, the last one first.
%% a few are quicker to look through as a list, but not many
entered(Id, Name, [_ | In], State) when is_map(In) ->
    is_map_key(Id, In) andalso circular(Id, Name, In, State),
    [Id | In#{Id => {map_size(In), Name}}];
entered(Id, Name, Seen, State) when length(Seen) >= 64 ->
    entered(Id, Name, [hd(Seen) | by_depth(Seen)], State);
entered(Id, Name, Seen, State) ->
    lists:member(Id, Seen) andalso circular(Id, Name, by_depth(Seen), State),
    [Id | Seen].

%% the same for an object that its holder need not hold, as toJSON may have made it
entered_as(State, Seen, Id, Name) ->
    case entered(Id, Name, Seen, State) of
        [_ | In] = Seen1 when is_map(In) -> Seen1;
        _ -> [Id, {Id, Name} | Seen]
    end.

by_depth(Seen) ->
    lists:foldr(fun({Id, Name}, In) -> In#{Id => {map_size(In), Name}};
                   (Id, In) when is_map_key(Id, In) -> In;
                   (Id, In) -> In#{Id => {map_size(In), none}}
                end, #{}, Seen).

depth([_ | In]) when is_map(In) -> map_size(In);
depth(Seen) -> length(Seen).

circular(Id, Name, In, #state{st = St} = State) ->
    {From, _} = maps:get(Id, In),
    Circle = lists:sort([{Depth, I, N} || {I, {Depth, N}} <- maps:to_list(In), Depth >= From]),
    Visits = visits(Circle, none, State),
    ?GENERAL:throw_circular(St, Visits, key_of(Name), Id).

visits([{_, Id, Name} | Circle], Holder, State) ->
    Key = case Name of
        none -> held_as(Id, Holder, State);
        _ -> key_of(Name)
    end,
    [{visit, Key, Id} | visits(Circle, Id, State)];
visits([], _, _) -> [].

held_as(_, none, _) -> arc_bytecode_key_ffi:named(<<>>);
held_as(V, Holder, State) ->
    Held = case ?CELL(Holder, State) of
        Cell when ?IS_SHAPED(Cell) ->
            [{K, ?SLOT_AT(Cell, Off)}
             || {K, Off} <- lists:keysort(2, maps:values(?OFFSETS(Cell)))];
        Cell when element(1, Cell) =:= ?SARRAY_TAG;
                  element(1, element(?SOBJECT_KIND, Cell)) =:= ?ARRAYOBJ_TAG ->
            Items = items_of(Cell, Holder, State),
            lists:zip(lists:seq(0, length(Items) - 1), Items);
        {?SOBJECT_TAG, _, _, Props, Els, _} ->
            {Names, Values} = all_entries(Props, Els),
            lists:zip(Names, Values)
    end,
    case lists:keyfind(V, 2, Held) of
        {K, _} -> key_of(K);
        false -> arc_bytecode_key_ffi:named(<<>>)
    end.
