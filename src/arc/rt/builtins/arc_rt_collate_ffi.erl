%% text put in order by its letters, then by their accents, then by their case
-module(arc_rt_collate_ffi).
-export([compare/3, base_letters/1]).

-compile({inline, [lower/1]}).

-define(FIRST_STEP, 256).
-define(IS_ASCII(W), (W) band 16#80808080808080 =:= 0).

%% -1, 0 or 1, or what Otherwise gives if an accent might decide. What is the
%% same at the start of both may be any text
compare(Same, Same, _) -> 0;
compare(A, B, Otherwise) ->
    Same = common_prefix(A, B, 0, ?FIRST_STEP),
    case {A, B} of
        {<<_:Same/binary, X, MoreA/binary>>, <<_:Same/binary, Y, MoreB/binary>>}
          when X < 16#80, Y < 16#80 ->
            case lower(X) - lower(Y) of
                N when N < 0 -> -1;
                N when N > 0 -> 1;
                0 when X > Y -> letters(MoreA, MoreB, -1, Otherwise);
                0 -> letters(MoreA, MoreB, 1, Otherwise)
            end;
        {<<_:Same/binary>>, <<_:Same/binary, Y, _/binary>>} when Y < 16#80 -> -1;
        {<<_:Same/binary, X, _/binary>>, <<_:Same/binary>>} when X < 16#80 -> 1;
        {<<_:Same/binary>>, <<_:Same/binary>>} -> 0;
        _ -> Otherwise()
    end.

%% The built-in counts a reduction for nearly every byte, so it only sees the last
%% few. What is the same is passed in steps that double until one is too long, and
%% then halve
common_prefix(A, B, N, Step) ->
    case {A, B} of
        {<<Same:Step/binary, MoreA/binary>>, <<Same:Step/binary, MoreB/binary>>} ->
            common_prefix(MoreA, MoreB, N + Step, Step * 2);
        _ -> last_of_prefix(A, B, N, Step div 2)
    end.

last_of_prefix(A, B, N, Step) when Step < ?FIRST_STEP ->
    N + binary:longest_common_prefix([A, B]);
last_of_prefix(A, B, N, Step) ->
    case {A, B} of
        {<<Same:Step/binary, MoreA/binary>>, <<Same:Step/binary, MoreB/binary>>} ->
            last_of_prefix(MoreA, MoreB, N + Step, Step div 2);
        _ -> last_of_prefix(A, B, N, Step div 2)
    end.

%% Case is the answer if the letters are the same
letters(A, B, Case, Otherwise) ->
    case {arc_rt_utf8_ffi:ascii_lower(A), arc_rt_utf8_ffi:ascii_lower(B)} of
        {{some, Same}, {some, Same}} -> Case;
        {{some, LowerA}, {some, LowerB}} when LowerA < LowerB -> -1;
        {{some, _}, {some, _}} -> 1;
        _ -> Otherwise()
    end.

lower(C) when C >= $A, C =< $Z -> C + 32;
lower(C) -> C.

%% lowercase text without its accents
base_letters(Text) -> base_letters(Text, <<>>).

base_letters(<<W:56, R/binary>>, Acc) when ?IS_ASCII(W) -> base_letters(R, <<Acc/binary, W:56>>);
base_letters(<<C, R/binary>>, Acc) when C < 16#80 -> base_letters(R, <<Acc/binary, C>>);
base_letters(<<C/utf8, R/binary>>, Acc) -> base_letters(R, <<Acc/binary, (letter(C))/binary>>);
base_letters(<<>>, Acc) -> Acc.

letter(C) when C >= $à, C =< $å; C =:= $ā -> <<"a">>;
letter(C) when C >= $è, C =< $ë; C =:= $ē -> <<"e">>;
letter(C) when C >= $ì, C =< $ï -> <<"i">>;
letter(C) when C >= $ò, C =< $ö; C =:= $ø -> <<"o">>;
letter(C) when C >= $ù, C =< $ü -> <<"u">>;
letter(C) when C =:= $ý; C =:= $ÿ -> <<"y">>;
letter($ñ) -> <<"n">>;
letter($ç) -> <<"c">>;
letter($ß) -> <<"ss">>;
letter($æ) -> <<"ae">>;
letter($œ) -> <<"oe">>;
letter(Mark) when Mark >= 16#300, Mark =< 16#36F -> <<>>;
letter(C) -> <<C/utf8>>.
