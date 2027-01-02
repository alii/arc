%% which place in the source each op of a function came from, in one binary.
%% It is written in runs of up to 16 ops with one place, as steps from each to
%% the next, so that most take two or three bytes:
%%
%%   0   Ops:4  Columns:11             on the same line
%%   10  Ops:4  Lines:5   Column:13    on a line close by
%%   110 Ops:4  Lines:20  Column:13
%%   111 Ops:5  Line:32   Column:32
%%
%% A function of more than 64 ops has a block for each 64, which starts over
%% from line 0, after a byte of ones and 32 bits for where each block is
-module(arc_line_table_ffi).
-export([from_runs/2, none/0, at/2]).

-define(BLOCK, 64).
-define(MOST, 16).
-define(PLACE(Line, Column), (((Line) bsl 32) bor (Column))).

%% each run is {Ops, Mark}, a mark {offset, Offset}, {'after', Offset} or
%% {line, Line}
from_runs(Runs, Places) ->
    case blocks(Runs, arc_places_ffi:from(Places), ?BLOCK, 0, 0, <<>>, []) of
        [] -> <<>>;
        %% a binary that was added to has room to spare
        [Only] -> binary:copy(Only);
        Blocks ->
            Index = starts(Blocks, 1 + 4 * length(Blocks), <<>>),
            iolist_to_binary([255, Index | Blocks])
    end.

none() -> <<>>.

starts([Block | Blocks], At, Acc) -> starts(Blocks, At + byte_size(Block), <<Acc/binary, At:32>>);
starts([], _, Acc) -> Acc.

%% Left is how many more ops the block that Out begins takes
blocks([{Ops, Mark} | Runs], Cursor, Left, Line, Column, Out, Blocks) ->
    case Mark of
        {line, Line1} ->
            run(Ops, Line1, 0, Runs, Cursor, Left, Line, Column, Out, Blocks);
        {Kind, Offset} ->
            At = case Kind of
                offset -> Offset;
                'after' -> arc_places_ffi:skip(Offset, Cursor)
            end,
            {Place, Cursor1} = arc_places_ffi:next(At, Cursor),
            run(Ops, Place bsr 32, Place band 16#FFFFFFFF, Runs, Cursor1, Left, Line, Column, Out, Blocks)
    end;
blocks([], _, _, _, _, <<>>, Blocks) -> lists:reverse(Blocks);
blocks([], _, _, _, _, Out, Blocks) -> lists:reverse(Blocks, [Out]).

run(0, _, _, Runs, Cursor, Left, Line, Column, Out, Blocks) ->
    blocks(Runs, Cursor, Left, Line, Column, Out, Blocks);
run(Ops, Line1, Column1, Runs, Cursor, 0, _, _, Out, Blocks) ->
    run(Ops, Line1, Column1, Runs, Cursor, ?BLOCK, 0, 0, <<>>, [Out | Blocks]);
run(Ops, Line1, Column1, Runs, Cursor, Left, Line, Column, Out, Blocks) ->
    N = min(min(Ops, Left), ?MOST),
    Lines = Line1 - Line,
    Columns = Column1 - Column,
    Out1 = if
        Lines =:= 0, Columns >= -1024, Columns < 1024 ->
            <<Out/binary, 0:1, (N - 1):4, Columns:11>>;
        Lines >= -16, Lines < 16, Column1 < 8192 ->
            <<Out/binary, 2:2, (N - 1):4, Lines:5, Column1:13>>;
        Lines >= -16#80000, Lines < 16#80000, Column1 < 8192 ->
            <<Out/binary, 6:3, (N - 1):4, Lines:20, Column1:13>>;
        true ->
            <<Out/binary, 7:3, (N - 1):5, Line1:32, Column1:32>>
    end,
    run(Ops - N, Line1, Column1, Runs, Cursor, Left - N, Line1, Column1, Out1, Blocks).

%% the first op is 1. 0 is nowhere
at(0, _) -> 0;
at(Op, <<255, Blocks/binary>> = Table) ->
    Before = ((Op - 1) div ?BLOCK) * 32,
    <<_:Before, Start:32, _/binary>> = Blocks,
    <<_:Start/binary, Block/binary>> = Table,
    find(Block, (Op - 1) rem ?BLOCK, 0, 0);
at(Op, Table) -> find(Table, Op - 1, 0, 0).

find(<<0:1, Ops:4, Columns:11/signed, Rest/binary>>, After, Line, Column) ->
    found(Rest, After - Ops, Line, Column + Columns);
find(<<2:2, Ops:4, Lines:5/signed, Column:13, Rest/binary>>, After, Line, _) ->
    found(Rest, After - Ops, Line + Lines, Column);
find(<<6:3, Ops:4, Lines:20/signed, Column:13, Rest/binary>>, After, Line, _) ->
    found(Rest, After - Ops, Line + Lines, Column);
find(<<7:3, Ops:5, Line:32, Column:32, Rest/binary>>, After, _, _) ->
    found(Rest, After - Ops, Line, Column);
find(<<>>, _, Line, Column) -> ?PLACE(Line, Column).

found(_, After, Line, Column) when After =< 0 -> ?PLACE(Line, Column);
found(Rest, After, Line, Column) -> find(Rest, After - 1, Line, Column).
