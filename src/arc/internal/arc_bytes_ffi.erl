%% offsets are clamped so nothing raises, and utf-8 is not validated. byte_size is only
%% quick where the compiler knows that what it gets is a binary
-module(arc_bytes_ffi).
-export([byte_at/2, ascii_at/2, unsafe_slice/3, drop_start/2, next_char_boundary/2, part/3,
         own/1, kept/1, unshared/1]).

-compile({inline, [own/1]}).

%% the vm copies a part up to this size by itself
-define(ON_HEAP, 64).
-define(MOST_COPIED, 1024).

%% the playground's vm gives the bytes from 16#80 up as negative numbers
byte_at(Bin, Pos) when is_binary(Bin), Pos >= 0, Pos < byte_size(Bin) -> binary:at(Bin, Pos) band 16#FF;
byte_at(_, _) -> -1.

%% the answers are made once, so that none is made on the heap
-define(FOUR(B), {some, <<(B)>>}, {some, <<(B + 1)>>}, {some, <<(B + 2)>>}, {some, <<(B + 3)>>}).
-define(SIXTEEN(B), ?FOUR(B), ?FOUR(B + 4), ?FOUR(B + 8), ?FOUR(B + 12)).
-define(ASCII, {?SIXTEEN(0), ?SIXTEEN(16), ?SIXTEEN(32), ?SIXTEEN(48),
                ?SIXTEEN(64), ?SIXTEEN(80), ?SIXTEEN(96), ?SIXTEEN(112)}).

ascii_at(Bin, Pos) when is_binary(Bin), Pos >= 0, Pos < byte_size(Bin) ->
    case binary:at(Bin, Pos) of
        B when B >= 0, B < 128 -> element(B + 1, ?ASCII);
        _ -> none
    end;
ascii_at(_, _) -> none.

unsafe_slice(Bin, Start, Len) when is_binary(Bin) ->
    Size = byte_size(Bin),
    S = min(max(Start, 0), Size),
    L = min(max(Len, 0), Size - S),
    binary:part(Bin, S, L).

drop_start(Bin, Start) when is_binary(Bin) ->
    Size = byte_size(Bin),
    S = min(max(Start, 0), Size),
    binary:part(Bin, S, Size - S).

%% may return a position past byte_size, where callers stop
next_char_boundary(Bin, Pos) when is_binary(Bin) ->
    next_boundary(Bin, max(Pos + 1, 0), byte_size(Bin)).

next_boundary(_Bin, P, Size) when P >= Size -> P;
next_boundary(Bin, P, Size) ->
    case binary:at(Bin, P) band 16#C0 of
        16#80 -> next_boundary(Bin, P + 1, Size);
        _ -> P
    end.

%% part of a text. It may outlive the text, all of which it would keep, so it is
%% a copy unless it is most of the text or takes much to copy
part(Bin, From, Size) when is_binary(Bin), Size =< ?MOST_COPIED, Size * 2 < byte_size(Bin) ->
    binary:copy(binary_part(Bin, From, Size));
part(Bin, From, Size) when is_binary(Bin), byte_size(Bin) =< ?MOST_COPIED -> binary_part(Bin, From, Size);
%% perhaps the last of many that were each most of the one before
part(Bin, From, Size) -> own(binary_part(Bin, From, Size)).

own(Part) when byte_size(Part) > ?ON_HEAP, byte_size(Part) =< ?MOST_COPIED -> kept(Part);
own(Part) -> Part.

%% a text that may be a short part of one that it shouldn't keep
unshared(Text) when is_binary(Text), byte_size(Text) > ?ON_HEAP -> binary:copy(Text);
unshared(Text) -> Text.

%% Bin, or a copy of it if it is part of one more than twice as long
kept(Bin) when is_binary(Bin), byte_size(Bin) =< ?ON_HEAP -> Bin;
kept(Bin) when is_binary(Bin) ->
    %% atomvm can't tell
    case erlang:system_info(machine) =:= "BEAM"
         andalso binary:referenced_byte_size(Bin) =< 2 * byte_size(Bin) of
        true -> Bin;
        false -> binary:copy(Bin)
    end.
