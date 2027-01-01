%% offsets are clamped so nothing raises, and utf-8 is not validated
-module(arc_bytes_ffi).
-export([unsafe_slice/3, drop_start/2, next_char_boundary/2, part/3, own/1, kept/1]).

-compile({inline, [own/1]}).

%% the vm copies a part up to this size by itself
-define(ON_HEAP, 64).
-define(MOST_COPIED, 1024).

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

%% part of a text. It may outlive the text, all of which it would keep, so it is
%% a copy unless it is most of the text or takes much to copy
part(Bin, From, Size) when Size =< ?MOST_COPIED, Size * 2 < byte_size(Bin) ->
    binary:copy(binary_part(Bin, From, Size));
part(Bin, From, Size) when byte_size(Bin) =< ?MOST_COPIED -> binary_part(Bin, From, Size);
%% perhaps the last of many that were each most of the one before
part(Bin, From, Size) -> own(binary_part(Bin, From, Size)).

own(Part) when byte_size(Part) > ?ON_HEAP, byte_size(Part) =< ?MOST_COPIED -> kept(Part);
own(Part) -> Part.

%% Bin, or a copy of it if it is part of one more than twice as long
kept(Bin) ->
    %% atomvm can't tell
    case erlang:system_info(machine) =:= "BEAM"
         andalso binary:referenced_byte_size(Bin) =< 2 * byte_size(Bin) of
        true -> Bin;
        false -> binary:copy(Bin)
    end.
