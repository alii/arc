%% offsets are clamped so nothing raises, and utf-8 is not validated
-module(arc_bytes_ffi).
-export([byte_at/2, ascii_at/2, unsafe_slice/3, drop_start/2, next_char_boundary/2]).

%% the playground's vm gives the bytes from 16#80 up as negative numbers
byte_at(Bin, Pos) when Pos >= 0, Pos < byte_size(Bin) -> binary:at(Bin, Pos) band 16#FF;
byte_at(_, _) -> -1.

%% the answers are made once, so that none is made on the heap
-define(FOUR(B), {some, <<(B)>>}, {some, <<(B + 1)>>}, {some, <<(B + 2)>>}, {some, <<(B + 3)>>}).
-define(SIXTEEN(B), ?FOUR(B), ?FOUR(B + 4), ?FOUR(B + 8), ?FOUR(B + 12)).
-define(ASCII, {?SIXTEEN(0), ?SIXTEEN(16), ?SIXTEEN(32), ?SIXTEEN(48),
                ?SIXTEEN(64), ?SIXTEEN(80), ?SIXTEEN(96), ?SIXTEEN(112)}).

ascii_at(Bin, Pos) when Pos >= 0, Pos < byte_size(Bin) ->
    case binary:at(Bin, Pos) of
        B when B >= 0, B < 128 -> element(B + 1, ?ASCII);
        _ -> none
    end;
ascii_at(_, _) -> none.

unsafe_slice(Bin, Start, Len) ->
    Size = byte_size(Bin),
    S = min(max(Start, 0), Size),
    L = min(max(Len, 0), Size - S),
    binary:part(Bin, S, L).

drop_start(Bin, Start) ->
    Size = byte_size(Bin),
    S = min(max(Start, 0), Size),
    binary:part(Bin, S, Size - S).

%% may return a position past byte_size, where callers stop
next_char_boundary(Bin, Pos) ->
    next_boundary(Bin, max(Pos + 1, 0), byte_size(Bin)).

next_boundary(_Bin, P, Size) when P >= Size -> P;
next_boundary(Bin, P, Size) ->
    case binary:at(Bin, P) band 16#C0 of
        16#80 -> next_boundary(Bin, P + 1, Size);
        _ -> P
    end.
