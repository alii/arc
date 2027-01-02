%% where the lines of a text begin, and which of its characters take more bytes
%% than UTF-16 units. A place is a line and a column in one integer, both from 1
-module(arc_places_ffi).
-export([whole/1, part/5, at/2, from/1, next/2, skip/2]).

-record(places, {
    text,
    first,   % the offset that line and column are of
    line,
    column,
    starts,  % 32 bits for each line that begins after that
    wide     % {Offset, Extra} of each character that isn't ASCII, 32 bits both.
             % Extra is how many bytes more than units there are up to its end
}).

-define(PLACE(Line, Column), (((Line) bsl 32) bor (Column))).

whole(Text) -> part(Text, 0, byte_size(Text), 1, 1).

part(Text, From, To, Line, Column) ->
    Size = To - From,
    <<_:From/binary, Part:Size/binary, _/binary>> = Text,
    {Starts, Wide} = scan(Part, From, <<>>, <<>>, 0),
    #places{text = Text, first = From, line = Line, column = Column, starts = Starts, wide = Wide}.

-define(DULL(C), C > $\r, C < 128).

scan(<<A, B, C, D, E, F, G, H, Rest/binary>>, At, Starts, Wide, Extra)
  when ?DULL(A), ?DULL(B), ?DULL(C), ?DULL(D), ?DULL(E), ?DULL(F), ?DULL(G), ?DULL(H) ->
    scan(Rest, At + 8, Starts, Wide, Extra);
scan(<<$\n, Rest/binary>>, At, Starts, Wide, Extra) ->
    scan(Rest, At + 1, <<Starts/binary, (At + 1):32>>, Wide, Extra);
scan(<<$\r, $\n, Rest/binary>>, At, Starts, Wide, Extra) ->
    scan(Rest, At + 2, <<Starts/binary, (At + 2):32>>, Wide, Extra);
scan(<<$\r, Rest/binary>>, At, Starts, Wide, Extra) ->
    scan(Rest, At + 1, <<Starts/binary, (At + 1):32>>, Wide, Extra);
scan(<<C, Rest/binary>>, At, Starts, Wide, Extra) when C < 128 ->
    scan(Rest, At + 1, Starts, Wide, Extra);
scan(<<C/utf8, Rest/binary>>, At, Starts, Wide, Extra) when C =:= 16#2028; C =:= 16#2029 ->
    scan(Rest, At + 3, <<Starts/binary, (At + 3):32>>, <<Wide/binary, At:32, (Extra + 2):32>>, Extra + 2);
scan(<<C/utf8, Rest/binary>>, At, Starts, Wide, Extra) when C < 16#800 ->
    scan(Rest, At + 2, Starts, <<Wide/binary, At:32, (Extra + 1):32>>, Extra + 1);
scan(<<C/utf8, Rest/binary>>, At, Starts, Wide, Extra) ->
    Size = if C < 16#10000 -> 3; true -> 4 end,
    scan(Rest, At + Size, Starts, <<Wide/binary, At:32, (Extra + 2):32>>, Extra + 2);
scan(<<>>, _, Starts, Wide, _) -> {Starts, Wide}.

at(Places, Offset) -> element(1, next(Offset, from(Places))).

%% looks up offsets that are mostly close to one another: the number of a line,
%% where it begins and how many wide characters are before that and before the
%% last offset
-record(cursor, {places, line = 0, start, before, wide = 0}).

from(#places{first = First} = Places) -> #cursor{places = Places, start = First, before = 0}.

next(Offset, #cursor{places = Places, line = I} = Cursor) ->
    #places{starts = Starts, line = Line, column = Column} = Places,
    case near(Offset, I, byte_size(Starts) div 4, 32, Starts) of
        I -> place(Offset, Line, Column, Cursor);
        0 -> place(Offset, Line, Column, from(Places));
        I1 ->
            Start = entry(I1 - 1, 32, Starts),
            Wide = near(Start - 1, Cursor#cursor.wide, byte_size(Places#places.wide) div 8, 64, Places#places.wide),
            place(Offset, Line, Column, Cursor#cursor{line = I1, start = Start, before = extra(Wide, Places#places.wide), wide = Wide})
    end.

place(Offset, Line, Column, #cursor{line = I, start = Start, before = Before, wide = W} = Cursor) ->
    First = case I of 0 -> Column; _ -> 1 end,
    case (Cursor#cursor.places)#places.wide of
        <<>> -> {?PLACE(Line + I, First + max(Offset - Start, 0)), Cursor};
        Wide ->
            case near(Offset - 1, W, byte_size(Wide) div 8, 64, Wide) of
                W -> {?PLACE(Line + I, First + max(Offset - Start - extra(W, Wide) + Before, 0)), Cursor};
                W1 -> {?PLACE(Line + I, First + max(Offset - Start - extra(W1, Wide) + Before, 0)), Cursor#cursor{wide = W1}}
            end
    end.

%% how many more bytes than units the first N wide characters have
extra(0, _) -> 0;
extra(N, Wide) -> entry(N * 2 - 1, 32, Wide).

%% the offset of the first thing at Offset or after it that is no space or comment
skip(Offset, #cursor{places = #places{text = Text}}) ->
    <<_:Offset/binary, Rest/binary>> = Text,
    Offset + spaces(Rest, 0).

spaces(<<C, Rest/binary>>, N) when C =:= $\s; C =:= $\n; C =:= $\t; C =:= $\r -> spaces(Rest, N + 1);
spaces(<<"/*", Rest/binary>>, N) -> comment(Rest, N + 2);
spaces(<<"//", Rest/binary>>, N) -> line_comment(Rest, N + 2);
spaces(_, N) -> N.

comment(<<"*/", Rest/binary>>, N) -> spaces(Rest, N + 2);
comment(<<_, Rest/binary>>, N) -> comment(Rest, N + 1);
comment(<<>>, N) -> N.

line_comment(<<$\n, Rest/binary>>, N) -> spaces(Rest, N + 1);
line_comment(<<_, Rest/binary>>, N) -> line_comment(Rest, N + 1);
line_comment(<<>>, N) -> N.

%% how many entries of a table are at Offset or before it, from a guess
near(Offset, I, Count, Bits, Table) ->
    After = I =:= Count orelse Offset < entry(I, Bits, Table),
    Before = I =:= 0 orelse Offset >= entry(I - 1, Bits, Table),
    case {Before, After} of
        {true, true} -> I;
        {true, false} when I + 1 =:= Count -> Count;
        {true, false} ->
            case Offset < entry(I + 1, Bits, Table) of
                true -> I + 1;
                false -> search(Offset, I + 2, Count, Bits, Table)
            end;
        {false, _} -> search(Offset, 0, I - 1, Bits, Table)
    end.

%% the same for a number that is from Low to High
search(_, Low, Low, _, _) -> Low;
search(Offset, Low, High, Bits, Table) ->
    Middle = (Low + High) bsr 1,
    case Offset < entry(Middle, Bits, Table) of
        true -> search(Offset, Low, Middle, Bits, Table);
        false -> search(Offset, Middle + 1, High, Bits, Table)
    end.

%% the 32 bits that begin entry I, from 0, of a table with entries of Bits
-compile({inline, [entry/3]}).
entry(I, Bits, Table) ->
    <<_:(I * Bits)/bits, Value:32, _/bits>> = Table,
    Value.
