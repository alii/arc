%% Keeps the text of a script or module small, for arc@bytecode@source_text.
%%
%% A short text stays as it is. A longer one is compressed in pieces, so that
%% reading a function takes only the ones it is in. It is then a tuple of where
%% each piece ends, in 32 bits, and the pieces in one binary.
-module(arc_source_text_ffi).
-export([keep/1, size/1, slice/3]).

%% a shorter text gets little smaller
-define(SHORT, 2048).
-define(PIECE, 32768).
%% of 9. Higher ones take far longer for a few percent
-define(LEVEL, 4).

%% The text may be a part of a far bigger binary, so a short one is copied
keep(Text) when byte_size(Text) < ?SHORT -> binary:copy(Text);
keep(Text) ->
    case erlang:system_info(machine) of
        "BEAM" ->
            Z = zlib:open(),
            ok = zlib:deflateInit(Z, ?LEVEL, deflated, -15, 8, default),
            Kept = compressed(Text, Z, 0, <<>>, []),
            ok = zlib:close(Z),
            Kept;
        %% the browser's vm has no zlib
        _ ->
            Text
    end.

compressed(<<>>, _, _, Ends, Pieces) ->
    {Ends, iolist_to_binary(lists:reverse(Pieces))};
compressed(Text, Z, At, Ends, Pieces) ->
    Size = min(byte_size(Text), ?PIECE),
    <<Piece:Size/binary, Rest/binary>> = Text,
    Compressed = zlib:deflate(Z, Piece, finish),
    ok = zlib:deflateReset(Z),
    End = At + iolist_size(Compressed),
    compressed(Rest, Z, End, <<Ends/binary, End:32>>, [Compressed | Pieces]).

size({Ends, Pieces}) -> byte_size(Ends) + byte_size(Pieces);
size(Text) -> byte_size(Text).

slice({Ends, Pieces}, Start, Size) ->
    First = Start div ?PIECE,
    Last = (Start + Size - 1) div ?PIECE,
    Read = iolist_to_binary([
        zlib:unzip(piece(I, Ends, Pieces))
     || I <- lists:seq(First, Last)
    ]),
    binary:copy(binary:part(Read, Start - First * ?PIECE, Size));
slice(Text, Start, Size) ->
    binary:copy(binary:part(Text, Start, Size)).

piece(0, <<End:32, _/binary>>, Pieces) ->
    binary:part(Pieces, 0, End);
piece(I, Ends, Pieces) ->
    Skip = 4 * (I - 1),
    <<_:Skip/binary, Start:32, End:32, _/binary>> = Ends,
    binary:part(Pieces, Start, End - Start).
