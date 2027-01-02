%% text that can have halves of surrogate pairs in it, see arc_rt_wtf8.hrl. Two halves
%% next to each other that make a codepoint are always written as that codepoint
-module(arc_rt_wtf8_ffi).
-export([half_at/2, valid/1, paired/1, meeting/2, joined/2, part/3, around_halves/2, graphemes/1]).
-export([codepoint_start/2, after_unit/2]).
-export([codepoints/1, units/1, from_units/1, to_utf16/2, from_utf16/2]).
-export([order/2, sort_key/1]).
-export([can_split/1, stand_ins/2, there/2, back/2, pairs_before/2, last_near/3, back_by/3]).

-include("arc_rt_wtf8.hrl").

-compile({inline, [between/3, back_by/3, pairs_before/3]}).

%% where the first half at or after a byte offset is, or none
half_at(B, From) ->
    %% most text has no such byte, and nothing finds that out as fast
    case binary:match(B, <<16#ED>>, [{scope, {From, byte_size(B) - From}}]) of
        nomatch -> none;
        {At, _} ->
            <<_:At/binary, R/binary>> = B,
            next_half(R, At)
    end.

next_half(<<W:56, R/binary>>, At) when ?HAS_NO_HALF(W) -> next_half(R, At + 7);
next_half(<<16#ED, C, _/binary>>, At) when C >= 16#A0 -> At;
next_half(<<_, R/binary>>, At) -> next_half(R, At + 1);
next_half(<<>>, _) -> none.

%% the same in utf-8, with U+FFFD for each half
valid(B) ->
    case half_at(B, 0) of
        none -> B;
        At -> valid(B, 0, At, <<>>)
    end.

valid(B, From, none, Acc) -> <<Acc/binary, (between(B, From, byte_size(B)))/binary>>;
valid(B, From, At, Acc) ->
    Next = half_at(B, At + 3),
    valid(B, At + 3, Next, <<Acc/binary, (between(B, From, At))/binary, 16#FFFD/utf8>>).

%% the same with a codepoint for each two halves that make one
paired(B) -> paired(B, 0, half_at(B, 0), <<>>).

paired(B, 0, none, _) -> B;
paired(B, From, none, Acc) -> <<Acc/binary, (between(B, From, byte_size(B)))/binary>>;
paired(B, From, At, Acc) ->
    <<_:At/binary, R/binary>> = B,
    case R of
        <<?HALF(H1, H2), ?HALF(L1, L2), _/binary>> when H1 >= 32, H1 < 48, L1 >= 48 ->
            C = ?WHOLE(?HALF_OF(H1, H2), ?HALF_OF(L1, L2)),
            paired(B, At + 6, half_at(B, At + 6),
                   <<Acc/binary, (between(B, From, At))/binary, C/utf8>>);
        _ -> paired(B, From, half_at(B, At + 3), Acc)
    end.

%% the codepoint made by a half at the end of A and one at the start of B, or none
meeting(A, <<?HALF(L1, L2), _/binary>>) when L1 >= 48, byte_size(A) >= 3 ->
    case binary_part(A, byte_size(A), -3) of
        <<?HALF(H1, H2)>> when H1 >= 32, H1 < 48 ->
            ?WHOLE(?HALF_OF(H1, H2), ?HALF_OF(L1, L2));
        _ -> none
    end;
meeting(_, _) -> none.

%% B after A
joined(A, B) ->
    case meeting(A, B) of
        none -> <<A/binary, B/binary>>;
        C -> <<(between(A, 0, byte_size(A) - 3))/binary, C/utf8,
               (between(B, 3, byte_size(B)))/binary>>
    end.

between(B, From, To) -> binary_part(B, From, To - From).

%% the text from one byte to another, which can both be halfway a codepoint. That is
%% 2 bytes into one of 4, and leaves a half of it
part(_, At, At) -> <<>>;
part(B, From, To) ->
    Front = case B of
        <<_:From/binary, 2:2, _:6, _/binary>> -> low_half(B, From - 2);
        _ -> <<>>
    end,
    Back = case B of
        <<_:To/binary, 2:2, _:6, _/binary>> -> high_half(B, To - 2);
        _ -> <<>>
    end,
    case {Front, Back} of
        {<<>>, <<>>} -> between(B, From, To);
        {_, <<>>} -> <<Front/binary, (between(B, From + 2, To))/binary>>;
        {<<>>, _} -> <<(between(B, From, To - 2))/binary, Back/binary>>;
        _ -> <<Front/binary, (between(B, From + 2, To - 2))/binary, Back/binary>>
    end.

low_half(B, At) ->
    <<_:At/binary, C/utf8, _/binary>> = B,
    <<?HALF(?LOW_HALF(C))>>.

high_half(B, At) ->
    <<_:At/binary, C/utf8, _/binary>> = B,
    <<?HALF(?HIGH_HALF(C))>>.

%% where the codepoint begins that a byte offset is at the start of or halfway
codepoint_start(B, At) ->
    case B of
        <<_:At/binary, 2:2, _:6, _/binary>> -> At - 2;
        _ -> At
    end.

%% the offset after the unit at one, or one more than the end if it is that
after_unit(B, At) ->
    case B of
        <<_:At/binary, C, _/binary>> when C >= 16#E0, C < 16#F0 -> At + 3;
        <<_:At/binary, C, _/binary>> when C >= 128 -> At + 2;
        _ -> At + 1
    end.

%% Fun of the text before, between and after the halves, which stay as they are
around_halves(B, Fun) ->
    case half_at(B, 0) of
        none -> Fun(B);
        At -> iolist_to_binary(around_halves(B, 0, At, Fun))
    end.

around_halves(B, From, none, Fun) -> [Fun(between(B, From, byte_size(B)))];
around_halves(B, From, At, Fun) ->
    [Fun(between(B, From, At)), binary_part(B, At, 3)
     | around_halves(B, At + 3, half_at(B, At + 3), Fun)].

%% a half is a character like any other here, and takes the marks that come after it
graphemes(B) ->
    case half_at(B, 0) of
        none -> 'gleam@string':to_graphemes(B);
        _ ->
            {Text, Map} = stand_ins(B, halves),
            graphemes('gleam@string':to_graphemes(Text), B, Map, 0, 0)
    end.

graphemes([G | Gs], B, Map, From, At) ->
    Next = At + byte_size(G),
    To = back(Map, Next),
    [between(B, From, To) | graphemes(Gs, B, Map, To, Next)];
graphemes([], _, _, _, _) -> [].

codepoints(<<C/utf8, R/binary>>) -> [C | codepoints(R)];
codepoints(<<?HALF(Hi, Lo), R/binary>>) -> [?HALF_OF(Hi, Lo) | codepoints(R)];
codepoints(<<>>) -> [].

units(<<C/utf8, R/binary>>) when C < 16#10000 -> [C | units(R)];
units(<<C/utf8, R/binary>>) -> [?HIGH_HALF(C), ?LOW_HALF(C) | units(R)];
units(<<?HALF(Hi, Lo), R/binary>>) -> [?HALF_OF(Hi, Lo) | units(R)];
units(<<>>) -> [].

from_units(Units) -> from_units(Units, <<>>).

from_units([High, Low | Units], Acc) when ?IS_HIGH_HALF(High), ?IS_LOW_HALF(Low) ->
    from_units(Units, <<Acc/binary, (?WHOLE(High, Low))/utf8>>);
from_units([U | Units], Acc) when ?IS_HALF(U) -> from_units(Units, <<Acc/binary, ?HALF(U)>>);
from_units([U | Units], Acc) -> from_units(Units, <<Acc/binary, U/utf8>>);
from_units([], Acc) -> Acc.

to_utf16(B, Endian) ->
    case half_at(B, 0) of
        none -> unicode:characters_to_binary(B, utf8, {utf16, Endian});
        _ when Endian =:= little -> << <<U:16/little>> || U <- units(B) >>;
        _ -> << <<U:16>> || U <- units(B) >>
    end.

%% a last odd byte is left out
from_utf16(Bin, Endian) ->
    case unicode:characters_to_binary(Bin, {utf16, Endian}, utf8) of
        B when is_binary(B) -> B;
        _ when Endian =:= little -> from_units([U || <<U:16/little>> <= Bin]);
        _ -> from_units([U || <<U:16>> <= Bin])
    end.

%% the order of two texts by unit, as -1, 0 or 1. Their bytes order them by codepoint,
%% which is the same unless one is past U+FFFF and the other from U+D800 up to there
order(A, B) -> order_from(common(A, B, 0), A, B).

common(<<V:56, W:56, X:56, Y:56, A/binary>>, <<V:56, W:56, X:56, Y:56, B/binary>>, N) ->
    common(A, B, N + 28);
common(<<W:56, A/binary>>, <<W:56, B/binary>>, N) -> common(A, B, N + 7);
common(<<C, A/binary>>, <<C, B/binary>>, N) -> common(A, B, N + 1);
common(_, _, N) -> N.

%% the bytes at N are the first that differ. Where it matters which text is past U+FFFF
%% they begin a codepoint in both
order_from(N, A, B) ->
    case {A, B} of
        {<<_:N/binary, X, _/binary>>, <<_:N/binary, Y, _/binary>>}
          when X >= 16#F0, Y >= 16#ED, Y < 16#F0 ->
            astral_order(between(A, N, byte_size(A)), between(B, N, byte_size(B)));
        {<<_:N/binary, X, _/binary>>, <<_:N/binary, Y, _/binary>>}
          when Y >= 16#F0, X >= 16#ED, X < 16#F0 ->
            -astral_order(between(B, N, byte_size(B)), between(A, N, byte_size(A)));
        _ when A < B -> -1;
        _ when A > B -> 1;
        _ -> 0
    end.

%% the same where A begins with a codepoint past U+FFFF, and B with one that isn't
astral_order(_, <<C/utf8, _/binary>>) when C < 16#D800 -> 1;
astral_order(_, <<_/utf8, _/binary>>) -> -1;
astral_order(<<C/utf8, _/binary>>, <<?HALF(Hi, Lo), R/binary>>) ->
    case {?HIGH_HALF(C), ?HALF_OF(Hi, Lo)} of
        {U, U} ->
            %% then it is the low half against what comes next, which is no low half
            case R of
                <<Next, _/binary>> when Next >= 16#EE, Next < 16#F0 -> -1;
                _ -> 1
            end;
        {High, U} when High < U -> -1;
        _ -> 1
    end.

%% bytes whose order is that of the units of B, which has each codepoint past U+FFFF
%% as its two halves
sort_key(B) -> sort_key(B, B, 0, 0, <<>>).

%% Acc is the key of what is before From, and B from there to At goes in as it is
sort_key(<<W:56, R/binary>>, B, From, At, Acc) when ?FOURS(W) =:= 0 ->
    sort_key(R, B, From, At + 7, Acc);
sort_key(<<C/utf8, R/binary>>, B, From, At, Acc) when C >= 16#10000 ->
    sort_key(R, B, At + 4, At + 4,
             <<Acc/binary, (between(B, From, At))/binary,
               ?HALF(?HIGH_HALF(C)), ?HALF(?LOW_HALF(C))>>);
sort_key(<<_, R/binary>>, B, From, At, Acc) -> sort_key(R, B, From, At + 1, Acc);
sort_key(<<>>, B, 0, _, _) -> B;
sort_key(<<>>, B, From, At, Acc) -> <<Acc/binary, (between(B, From, At))/binary>>.

%% whether text begins or ends with a half that can be half of a codepoint of another,
%% where a search by byte would miss it
can_split(<<16#ED, C, _/binary>>) when C >= 16#B0 -> true;
can_split(B) when byte_size(B) >= 3 ->
    case binary_part(B, byte_size(B), -3) of
        <<16#ED, C, _>> when C >= 16#A0, C < 16#B0 -> true;
        _ -> false
    end;
can_split(_) -> false.

%% B for who can't read halves or has to read codepoints past U+FFFF by half, with a
%% codepoint for each half. As is one of
%%   units   the halves of codepoints past U+FFFF too
%%   halves  only the ones by themselves
%% and what places in the one are in the other, for there/2 and back/2
stand_ins(B, As) -> stand_ins(B, As, B, 0, 0, <<>>, <<>>).

%% Text stands for what is before From, and B from there to At goes in as it is. Map has
%% for every half the byte after it in B and in Text
stand_ins(<<W:56, R/binary>>, As, B, From, At, Text, Map) when ?FROM_ED(W) =:= 0 ->
    stand_ins(R, As, B, From, At + 7, Text, Map);
stand_ins(<<?HALF(Hi, Lo), R/binary>>, As, B, From, At, Text, Map) when Hi >= 32 ->
    Text1 = <<Text/binary, (between(B, From, At))/binary,
              (?STAND_IN(?HALF_OF(Hi, Lo)))/utf8>>,
    Past = At + 3,
    stand_ins(R, As, B, Past, Past, Text1, <<Map/binary, Past:32, (byte_size(Text1)):32>>);
stand_ins(<<C/utf8, R/binary>>, units, B, From, At, Text, Map) when C >= 16#10000 ->
    Text1 = <<Text/binary, (between(B, From, At))/binary, (?STAND_IN(?HIGH_HALF(C)))/utf8,
              (?STAND_IN(?LOW_HALF(C)))/utf8>>,
    Past = At + 4,
    Size = byte_size(Text1),
    stand_ins(R, units, B, Past, Past, Text1,
              <<Map/binary, (At + 2):32, (Size - 4):32, Past:32, Size:32>>);
stand_ins(<<_, R/binary>>, As, B, From, At, Text, Map) ->
    stand_ins(R, As, B, From, At + 1, Text, Map);
stand_ins(<<>>, _, B, From, At, Text, Map) ->
    {<<Text/binary, (between(B, From, At))/binary>>, Map}.

%% where a byte offset of B is in the text with stand-ins, and the other way around
there(Map, At) ->
    case pairs_before(Map, 0, At) of
        0 -> At;
        Count ->
            Skip = Count * 8 - 8,
            <<_:Skip/binary, Here:32, There:32, _/binary>> = Map,
            There + At - Here
    end.

back(Map, At) -> back_by(Map, pairs_before(Map, At), At).

%% back/2 in two steps, the first of which gives how many of the map's pairs are at or
%% before At. last_near/3 looks from Near down, for an At that is where that was found or
%% before it
pairs_before(Map, At) -> pairs_before(Map, 4, At).

last_near(_, _, 0) -> 0;
last_near(Map, At, Near) ->
    Skip = Near * 8 - 4,
    case Map of
        <<_:Skip/binary, There:32, _/binary>> when There > At -> last_near(Map, At, Near - 1);
        _ -> Near
    end.

back_by(_, 0, At) -> At;
back_by(Map, Count, At) ->
    Skip = Count * 8 - 8,
    <<_:Skip/binary, Here:32, There:32, _/binary>> = Map,
    Here + At - There.

%% by what a pair has Column bytes in
pairs_before(Map, Column, At) -> pairs_before(Map, Column, At, 0, byte_size(Map) div 8).

pairs_before(_, _, _, Lo, Lo) -> Lo;
%% the ones before Lo are, and the ones from Hi are not
pairs_before(Map, Column, At, Lo, Hi) ->
    Mid = (Lo + Hi) div 2,
    Skip = Mid * 8 + Column,
    case Map of
        <<_:Skip/binary, Off:32, _/binary>> when Off =< At ->
            pairs_before(Map, Column, At, Mid + 1, Hi);
        _ -> pairs_before(Map, Column, At, Lo, Mid)
    end.
