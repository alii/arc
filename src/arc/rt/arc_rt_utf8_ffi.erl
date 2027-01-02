%% indexes by codepoint; invalid utf-8 crashes on purpose, so there are no fallback clauses
%% TODO(Deviation): js indexes by utf-16 code unit
-module(arc_rt_utf8_ffi).
-compile({no_auto_import, [length/1]}).
-export([char_at/2, length/1,
         char_at_offset/2, replacement_codepoint/0]).
-export([find/3, find_last/3, is_at/3, index_of/3, contains/3, has_byte/2]).
-export([slice/3, explode/1]).
-export([matches/3, split/3, next_parts/1, repeat/2, replace_literal/4]).
-export([ascii_upper/1, ascii_lower/1, uppercase/1, lowercase/1]).
-export([pieces/2, split_once/2, pop/1]).
-export([trim_js_ws/1, trim_leading_js_ws/1, trim_trailing_js_ws/1]).

-include("arc_rt_layout.hrl").

%% how many bytes a search from the end looks through first, and at most at a time
-define(FIRST_CHUNK, 256).
-define(LAST_CHUNK, 65536).
-define(SHORT_SEARCH, 64).
-define(FEW_PARTS, 16).
%% a few parts of a text longer than this don't keep all of it
-define(WORTH_LETTING_GO, 1024).
-define(WINDOW, 65536).

char_at(Bin, Idx) ->
    case string_codepoint_at(Bin, Idx) of
        {some, C} -> {some, <<C/utf8>>};
        none -> none
    end.

string_codepoint_at(Bin, Idx) when Idx >= 0 ->
    Off = cp_off(Bin, Idx),
    case Bin of
        <<_:Off/binary, C/utf8, _/binary>> -> {some, C};
        _ -> none
    end;
string_codepoint_at(_, _) -> none.

char_at_offset(Bin, Off) when Off >= 0, Off < byte_size(Bin) ->
    <<_:Off/binary, C/utf8, _/binary>> = Bin,
    Ch = <<C/utf8>>,
    {some, {Ch, Off + byte_size(Ch)}};
char_at_offset(_, _) -> none.

replacement_codepoint() -> 16#FFFD.

length(Bin) -> cp_length(Bin, 0).
%% 56 bits = 7 ascii bytes, still a small int
cp_length(<<W1:56, W2:56, W3:56, W4:56, W5:56, W6:56, W7:56, W8:56,
            Rest/binary>>, N)
    when (W1 bor W2 bor W3 bor W4 bor W5 bor W6 bor W7 bor W8)
         band 16#80808080808080 =:= 0 ->
    cp_length(Rest, N + 56);
cp_length(<<W1:56, W2:56, Rest/binary>>, N)
    when (W1 bor W2) band 16#80808080808080 =:= 0 ->
    cp_length(Rest, N + 14);
cp_length(<<C, Rest/binary>>, N) when C < 16#80 -> cp_length(Rest, N + 1);
cp_length(<<>>, N) -> N;
cp_length(Bin, N) -> cp_length_mb(Bin, N).

%% runs of non-ascii, by lead byte
cp_length_mb(<<C, _, _, Rest/binary>>, N) when C >= 16#E0, C < 16#F0 ->
    cp_length_mb(Rest, N + 1);
cp_length_mb(<<C, _, Rest/binary>>, N) when C >= 16#C0, C < 16#E0 ->
    cp_length_mb(Rest, N + 1);
cp_length_mb(<<C, _, _, _, Rest/binary>>, N) when C >= 16#F0 ->
    cp_length_mb(Rest, N + 1);
cp_length_mb(<<C, _/binary>> = Bin, N) when C < 16#80 -> cp_length(Bin, N);
cp_length_mb(<<>>, N) -> N;
cp_length_mb(Bin, _) -> erlang:error({invalid_utf8, Bin}).

%% a byte as often as a word has room for, and whether none of seven is that one
-define(SEVEN(C), ((C) * 16#01010101010101)).
-define(LACKS(W, Seven),
        ((((W) bxor (Seven)) - 16#01010101010101) band bnot ((W) bxor (Seven))
         band 16#80808080808080 =:= 0)).

has_byte(Bin, C) -> has_byte(Bin, C, ?SEVEN(C)).

has_byte(<<W:56, R/binary>>, C, Seven)
  when is_integer(Seven), 0 =< Seven, Seven < 1 bsl 56, ?LACKS(W, Seven) ->
    has_byte(R, C, Seven);
has_byte(<<C, _/binary>>, C, _) -> true;
has_byte(<<_, R/binary>>, C, Seven) -> has_byte(R, C, Seven);
has_byte(<<>>, _, _) -> false.

%% whether Needle begins at byte From or after
contains(_Hay, <<>>, _) -> true;
contains(Hay, Needle, From) -> find(Hay, Needle, From) =/= nomatch.

%% whether Needle begins at byte At
is_at(_, _, At) when At < 0 -> false;
is_at(Hay, Needle, At) ->
    Size = byte_size(Needle),
    case Hay of
        <<_:At/binary, Needle:Size/binary, _/binary>> -> true;
        _ -> false
    end.

%% byte offset of a non-empty Needle at or after byte From. binary:match/3
%% compiles its pattern every time, which a short search does not make up for
find(Hay, <<First, Rest/binary>>, From) when byte_size(Hay) - From =< ?SHORT_SEARCH ->
    <<_:From/binary, Tail/binary>> = Hay,
    scan(Tail, First, Rest, byte_size(Rest), From, ?SEVEN(First));
find(Hay, Needle, From) ->
    case binary:match(Hay, Needle, [{scope, {From, byte_size(Hay) - From}}]) of
        {At, _} -> At;
        nomatch -> nomatch
    end.

scan(<<W:56, Tail/binary>>, First, Rest, Size, At, Seven)
  when is_integer(Seven), 0 =< Seven, Seven < 1 bsl 56, ?LACKS(W, Seven) ->
    scan(Tail, First, Rest, Size, At + 7, Seven);
scan(Bin, First, Rest, Size, At, Seven) -> scan_each(Bin, First, Rest, Size, At, Seven).

scan_each(<<First, _/binary>>, First, _, 0, At, _) -> At;
scan_each(<<First, Tail/binary>>, First, Rest, Size, At, Seven) ->
    case Tail of
        <<Rest:Size/binary, _/binary>> -> At;
        _ -> scan(Tail, First, Rest, Size, At + 1, Seven)
    end;
scan_each(<<_, Tail/binary>>, First, Rest, Size, At, Seven) ->
    scan_each(Tail, First, Rest, Size, At + 1, Seven);
scan_each(<<>>, _, _, _, _, _) -> nomatch.

index_of(Hay, <<>>, From) ->
    {some, clamp_cp(Hay, From)};
index_of(Hay, Needle, From) ->
    Start = cp_off(Hay, max(From, 0)),
    case find(Hay, Needle, Start) of
        nomatch -> none;
        BytePos -> {some, cp_length(binary:part(Hay, 0, BytePos), 0)}
    end.

%% byte offset of the last non-empty Needle that begins at byte From or before
find_last(Hay, Needle, From) ->
    case min(From, byte_size(Hay) - byte_size(Needle)) of
        Hi when Hi < 0 -> nomatch;
        Hi when Hi + byte_size(Needle) =< ?SHORT_SEARCH ->
            last_find(binary:part(Hay, 0, Hi + byte_size(Needle)), Needle, 0, nomatch);
        Hi ->
            Chunk = max(?FIRST_CHUNK, 2 * byte_size(Needle)),
            scan_back(Hay, Needle, max(0, Hi - Chunk + 1), Hi, Chunk)
    end.

last_find(Hay, Needle, From, Last) ->
    case find(Hay, Needle, From) of
        nomatch -> Last;
        At -> last_find(Hay, Needle, At + 1, At)
    end.

scan_back(Hay, Needle, Lo, Hi, Chunk) ->
    M = byte_size(Needle),
    case binary:split(binary:part(Hay, Lo, Hi + M - Lo), Needle, [global]) of
        [_] when Lo =:= 0 -> nomatch;
        [_] ->
            Chunk1 = max(Chunk, min(8 * Chunk, ?LAST_CHUNK)),
            scan_back(Hay, Needle, max(0, Lo - Chunk1), Lo - 1, Chunk1);
        Parts ->
            L = Hi - byte_size(lists:last(Parts)),
            latest_overlap(Hay, Needle, L, min(L + M - 1, Hi))
    end.

latest_overlap(_Hay, _Needle, L, Pos) when Pos =< L -> L;
latest_overlap(Hay, Needle, L, Pos) ->
    case binary:part(Hay, Pos, byte_size(Needle)) of
        Needle -> Pos;
        _Other -> latest_overlap(Hay, Needle, L, Pos - 1)
    end.

clamp_cp(Hay, From) -> min(max(From, 0), length(Hay)).

slice(Bin, Start, Len) when Start >= 0, Len > 0 ->
    Off = cp_off(Bin, Start),
    <<_:Off/binary, Rest/binary>> = Bin,
    binary:part(Bin, Off, cp_off(Rest, Len));
slice(_, _, _) -> <<>>.

explode(Bin) -> cp_explode(Bin, []).
cp_explode(<<>>, Acc) -> lists:reverse(Acc);
cp_explode(<<C/utf8, Rest/binary>>, Acc) -> cp_explode(Rest, [<<C/utf8>> | Acc]).

%% byte offsets of every occurrence, or of the first alone. The empty text is
%% before every character and at the end
matches(_, <<>>, false) -> [0];
matches(Hay, <<>>, true) -> boundaries(Hay, 0);
matches(Hay, Needle, false) ->
    case find(Hay, Needle, 0) of
        nomatch -> [];
        At -> [At]
    end;
matches(Hay, Needle, true) when byte_size(Hay) =< ?SHORT_SEARCH -> each(Hay, Needle, 0);
matches(Hay, Needle, true) ->
    case erlang:system_info(machine) of
        "BEAM" -> [At || {At, _} <- binary:matches(Hay, Needle)];
        %% atomvm has no binary:matches
        _ -> each(Hay, Needle, 0)
    end.

each(Hay, Needle, From) ->
    case find(Hay, Needle, From) of
        nomatch -> [];
        At -> [At | each(Hay, Needle, At + byte_size(Needle))]
    end.

boundaries(<<C, R/binary>>, At) when C < 16#80 -> [At | boundaries(R, At + 1)];
boundaries(<<C/utf8, R/binary>>, At) -> [At | boundaries(R, At + byte_size(<<C/utf8>>))];
boundaries(<<>>, At) -> [At].

%% looking for a few parts one at a time beats splitting all of a long text
split(Hay, Sep, Lim) when byte_size(Hay) =< ?SHORT_SEARCH; Lim =< ?FEW_PARTS ->
    parts(Hay, Sep, 0, Lim);
split(Hay, Sep, Lim) ->
    Parts = binary:split(Hay, Sep, [global]),
    case erlang:length(Parts) of
        1 -> [Hay];
        N when N > Lim -> lists:sublist(Parts, Lim);
        N when N =< ?FEW_PARTS, byte_size(Hay) > ?WORTH_LETTING_GO ->
            [arc_bytes_ffi:own(Part) || Part <- Parts];
        _ -> Parts
    end.

pieces(Hay, Sep) -> binary:split(Hay, Sep, [global]).

split_once(Hay, Sep) ->
    case binary:split(Hay, Sep) of
        [Before, After] -> {some, {Before, After}};
        [_] -> none
    end.

pop(<<C/utf8, Rest/binary>>) -> {some, {<<C/utf8>>, Rest}};
pop(<<>>) -> none.

parts(_, _, _, 0) -> [];
parts(Hay, Sep, From, Lim) ->
    case find(Hay, Sep, From) of
        nomatch -> [?PIECE(Hay, From, (byte_size(Hay) - From))];
        At -> [?PIECE(Hay, From, (At - From)) | parts(Hay, Sep, At + byte_size(Sep), Lim - 1)]
    end.

%% a few parts at a time: those that end in the next window of Hay, and what to go on
%% with or done. The first begins at Start, and no Sep between there and Seen
next_parts({Hay, Sep, Start, Seen, Lim}) ->
    To = min(Seen + ?WINDOW + byte_size(Sep), byte_size(Hay)),
    Parts = binary:split(binary_part(Hay, Start, To - Start), Sep,
                         [global, {scope, {Seen - Start, To - Seen}}]),
    case erlang:length(Parts) - 1 of
        N when N >= Lim -> {lists:sublist(Parts, Lim), done};
        _ when To =:= byte_size(Hay) -> {Parts, done};
        N ->
            {Ended, [Begun]} = lists:split(N, Parts),
            Start1 = To - byte_size(Begun),
            {Ended, {Hay, Sep, Start1, max(Start1, To - byte_size(Sep) + 1), Lim - N}}
    end.

%% search is non-empty. atomvm's replace refuses an empty text
replace_literal(<<>>, _, _, _) -> <<>>;
replace_literal(Hay, Search, Repl, true) ->
    case find(Hay, Search, 0) of
        nomatch -> Hay;
        _ -> binary:replace(Hay, Search, Repl, [global])
    end;
replace_literal(Hay, Search, Repl, false) ->
    case find(Hay, Search, 0) of
        nomatch -> Hay;
        At ->
            Past = At + byte_size(Search),
            <<_:Past/binary, Rest/binary>> = Hay,
            <<Hay:At/binary, Repl/binary, Rest/binary>>
    end.

repeat(Bin, N) when N > 1024, byte_size(Bin) < 1024 ->
    Block = binary:copy(Bin, 1024),
    iolist_to_binary([binary:copy(Bin, N rem 1024) | lists:duplicate(N div 1024, Block)]);
repeat(Bin, 1) -> Bin;
repeat(Bin, N) when N > 0 -> binary:copy(Bin, N);
repeat(_, _) -> <<>>.

cp_off(Bin, N) -> cp_off(Bin, N, 0).

cp_off(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N, Off)
    when N >= 28, (W1 bor W2 bor W3 bor W4) band 16#80808080808080 =:= 0 ->
    cp_off(R, N - 28, Off + 28);
cp_off(<<W:56, R/binary>>, N, Off)
    when N >= 7, W band 16#80808080808080 =:= 0 ->
    cp_off(R, N - 7, Off + 7);
cp_off(<<C, R/binary>>, N, Off) when N >= 1, C < 16#80 ->
    cp_off(R, N - 1, Off + 1);
cp_off(<<C, _, R/binary>>, N, Off) when N >= 1, C >= 16#C0, C < 16#E0 ->
    cp_off(R, N - 1, Off + 2);
cp_off(<<C, _, _, R/binary>>, N, Off) when N >= 1, C >= 16#E0, C < 16#F0 ->
    cp_off(R, N - 1, Off + 3);
cp_off(<<C, _, _, _, R/binary>>, N, Off) when N >= 1, C >= 16#F0 ->
    cp_off(R, N - 1, Off + 4);
cp_off(<<>>, _N, Off) -> Off;
cp_off(_Bin, 0, Off) -> Off.

-define(UPPER_LO, 16#1F1F1F1F1F1F1F).
-define(UPPER_HI, 16#05050505050505).
-define(LOWER_LO, 16#3F3F3F3F3F3F3F).
-define(LOWER_HI, 16#25252525252525).

ascii_upper(Bin) -> ascii_map(Bin, ?UPPER_LO, ?UPPER_HI).
ascii_lower(Bin) -> ascii_map(Bin, ?LOWER_LO, ?LOWER_HI).

-define(IS_ASCII(W), (W) band 16#80808080808080 =:= 0).
-define(RECASED(W), ?RECASED(W, Lo, Hi)).
-define(RECASED(W, L, H),
        ((W) bxor (((((W) + (L)) band (bnot ((W) + (H)))) band 16#80808080808080) bsr 2))).

%% up to four words are made at once, with no binary to grow
ascii_map(Bin, Lo, Hi) when byte_size(Bin) =< 7 ->
    N = bit_size(Bin),
    case Bin of
        <<A:N>> when ?IS_ASCII(A) -> {some, <<?RECASED(A):N>>};
        _ -> none
    end;
ascii_map(Bin, Lo, Hi) when byte_size(Bin) =< 14 ->
    N = bit_size(Bin) - 56,
    case Bin of
        <<A:56, B:N>> when ?IS_ASCII(A bor B) -> {some, <<?RECASED(A):56, ?RECASED(B):N>>};
        _ -> none
    end;
ascii_map(Bin, Lo, Hi) when byte_size(Bin) =< 21 ->
    N = bit_size(Bin) - 112,
    case Bin of
        <<A:56, B:56, C:N>> when ?IS_ASCII(A bor B bor C) ->
            {some, <<?RECASED(A):56, ?RECASED(B):56, ?RECASED(C):N>>};
        _ -> none
    end;
ascii_map(Bin, Lo, Hi) when byte_size(Bin) =< 28 ->
    N = bit_size(Bin) - 168,
    case Bin of
        <<A:56, B:56, C:56, D:N>> when ?IS_ASCII(A bor B bor C bor D) ->
            {some, <<?RECASED(A):56, ?RECASED(B):56, ?RECASED(C):56, ?RECASED(D):N>>};
        _ -> none
    end;
ascii_map(Bin, Lo, Hi) -> ascii_map(Bin, Lo, Hi, <<>>).

ascii_map(<<W:56, Rest/binary>>, Lo, Hi, Acc) when W band 16#80808080808080 =:= 0 ->
    M = ((W + Lo) band (bnot (W + Hi))) band 16#80808080808080,
    ascii_map(Rest, Lo, Hi, <<Acc/binary, (W bxor (M bsr 2)):56>>);
ascii_map(<<C, Rest/binary>>, Lo, Hi, Acc) when C < 16#80 ->
    M = ((C + (Lo band 16#FF)) band (bnot (C + (Hi band 16#FF)))) band 16#80,
    ascii_map(Rest, Lo, Hi, <<Acc/binary, (C bxor (M bsr 2))>>);
ascii_map(<<>>, _Lo, _Hi, Acc) -> {some, Acc};
ascii_map(_Bin, _Lo, _Hi, _Acc) -> none.

%% the case pairs of latin-1 are 32 apart and all begin with 16#C3, those of
%% cyrillic up to U+045F are 32 or 80 apart. Otp does the rest from the first
%% character that is neither one of them nor one without a case
-define(CASELESS_2(C1, C2), C1 =:= 16#C2, C2 =/= 16#B5).
%% some punctuation and symbols, kana, han and hangul
-define(CASELESS_3(C1, C2, C3),
        C1 >= 16#E3, C1 =< 16#E9; C1 >= 16#EB, C1 =< 16#ED; C1 =:= 16#EA, C2 >= 16#B0;
        C1 =:= 16#E2, C2 >= 16#94, C2 =< 16#9F; C1 =:= 16#E2, C2 =:= 16#80;
        C1 =:= 16#E2, C2 =:= 16#82; C1 =:= 16#EF, C2 =:= 16#BC, C3 < 16#A1).

uppercase(Bin) -> ?SETTLED(upper(Bin, <<>>)).
lowercase(Bin) -> ?SETTLED(lower(Bin, <<>>)).

upper(<<W:56, R/binary>>, Acc) when ?IS_ASCII(W) ->
    upper(R, <<Acc/binary, (?RECASED(W, ?UPPER_LO, ?UPPER_HI)):56>>);
upper(<<C, R/binary>>, Acc) when C >= $a, C =< $z -> upper(R, <<Acc/binary, (C - 32)>>);
upper(<<C, R/binary>>, Acc) when C < 16#80 -> upper(R, <<Acc/binary, C>>);
upper(<<"ß"/utf8, R/binary>>, Acc) -> upper(R, <<Acc/binary, "SS">>);
upper(<<16#C3, C, R/binary>>, Acc) when C >= 16#A0, C < 16#BF, C =/= 16#B7 ->
    upper(R, <<Acc/binary, 16#C3, (C - 32)>>);
upper(<<16#C3, C, R/binary>>, Acc) when C < 16#BF -> upper(R, <<Acc/binary, 16#C3, C>>);
upper(<<16#D0, C, R/binary>>, Acc) when C >= 16#B0 ->
    upper(R, <<Acc/binary, 16#D0, (C - 32)>>);
upper(<<16#D0, C, R/binary>>, Acc) -> upper(R, <<Acc/binary, 16#D0, C>>);
upper(<<16#D1, C, R/binary>>, Acc) when C < 16#90 ->
    upper(R, <<Acc/binary, 16#D0, (C + 32)>>);
upper(<<16#D1, C, R/binary>>, Acc) when C < 16#A0 ->
    upper(R, <<Acc/binary, 16#D0, (C - 16)>>);
upper(<<C1, C2, R/binary>>, Acc) when ?CASELESS_2(C1, C2) ->
    upper(R, <<Acc/binary, C1, C2>>);
upper(<<C1, C2, C3, R/binary>>, Acc) when ?CASELESS_3(C1, C2, C3) ->
    upper(R, <<Acc/binary, C1, C2, C3>>);
upper(<<16#F0, 16#9F, C:16, R/binary>>, Acc) -> upper(R, <<Acc/binary, 16#F0, 16#9F, C:16>>);
upper(<<>>, Acc) -> Acc;
upper(Rest, Acc) -> <<Acc/binary, (string:uppercase(Rest))/binary>>.

lower(<<W:56, R/binary>>, Acc) when ?IS_ASCII(W) ->
    lower(R, <<Acc/binary, (?RECASED(W, ?LOWER_LO, ?LOWER_HI)):56>>);
lower(<<C, R/binary>>, Acc) when C >= $A, C =< $Z -> lower(R, <<Acc/binary, (C + 32)>>);
lower(<<C, R/binary>>, Acc) when C < 16#80 -> lower(R, <<Acc/binary, C>>);
lower(<<16#C3, C, R/binary>>, Acc) when C < 16#9F, C =/= 16#97 ->
    lower(R, <<Acc/binary, 16#C3, (C + 32)>>);
lower(<<16#C3, C, R/binary>>, Acc) -> lower(R, <<Acc/binary, 16#C3, C>>);
lower(<<16#D0, C, R/binary>>, Acc) when C < 16#90 ->
    lower(R, <<Acc/binary, 16#D1, (C + 16)>>);
lower(<<16#D0, C, R/binary>>, Acc) when C < 16#A0 ->
    lower(R, <<Acc/binary, 16#D0, (C + 32)>>);
lower(<<16#D0, C, R/binary>>, Acc) when C < 16#B0 ->
    lower(R, <<Acc/binary, 16#D1, (C - 32)>>);
lower(<<16#D0, C, R/binary>>, Acc) -> lower(R, <<Acc/binary, 16#D0, C>>);
lower(<<16#D1, C, R/binary>>, Acc) when C < 16#A0 -> lower(R, <<Acc/binary, 16#D1, C>>);
lower(<<C1, C2, R/binary>>, Acc) when ?CASELESS_2(C1, C2) ->
    lower(R, <<Acc/binary, C1, C2>>);
lower(<<C1, C2, C3, R/binary>>, Acc) when ?CASELESS_3(C1, C2, C3) ->
    lower(R, <<Acc/binary, C1, C2, C3>>);
lower(<<16#F0, 16#9F, C:16, R/binary>>, Acc) -> lower(R, <<Acc/binary, 16#F0, 16#9F, C:16>>);
lower(<<>>, Acc) -> Acc;
lower(Rest, Acc) -> <<Acc/binary, (string:lowercase(Rest))/binary>>.

trim_js_ws(Bin) -> trim_trailing_js_ws(trim_leading_js_ws(Bin)).

%% a text with nothing to trim is given back itself and not as a piece of itself, since
%% the next append to a piece copies it
trim_leading_js_ws(Bin) ->
    case after_js_ws(Bin) of
        Rest when byte_size(Rest) =:= byte_size(Bin) -> Bin;
        Rest -> Rest
    end.

after_js_ws(<<C, R/binary>>)
    when C =:= 16#09; C =:= 16#0A; C =:= 16#0B; C =:= 16#0C; C =:= 16#0D;
         C =:= 16#20 ->
    after_js_ws(R);
after_js_ws(<<16#C2, 16#A0, R/binary>>) -> after_js_ws(R);
after_js_ws(<<16#E1, 16#9A, 16#80, R/binary>>) -> after_js_ws(R);
after_js_ws(<<16#E2, 16#80, C, R/binary>>)
    when C >= 16#80, C =< 16#8A; C =:= 16#A8; C =:= 16#A9; C =:= 16#AF ->
    after_js_ws(R);
after_js_ws(<<16#E2, 16#81, 16#9F, R/binary>>) -> after_js_ws(R);
after_js_ws(<<16#E3, 16#80, 16#80, R/binary>>) -> after_js_ws(R);
after_js_ws(<<16#EF, 16#BB, 16#BF, R/binary>>) -> after_js_ws(R);
after_js_ws(Bin) -> Bin.

trim_trailing_js_ws(Bin) ->
    Size = byte_size(Bin),
    case trail(Bin, Size) of
        Size -> Bin;
        Keep -> binary:part(Bin, 0, Keep)
    end.

%% the playground's vm gives the bytes from 16#80 up as negative numbers
-define(BYTE_AT(Bin, Off), (binary:at(Bin, Off) band 16#FF)).

trail(_Bin, 0) -> 0;
trail(Bin, N) ->
    case ?BYTE_AT(Bin, N - 1) of
        C when C =:= 16#20; C >= 16#09, C =< 16#0D -> trail(Bin, N - 1);
        C when C >= 16#80, N >= 2 ->
            case ws_tail(Bin, N, C) of
                0 -> N;
                L -> trail(Bin, N - L)
            end;
        _ -> N
    end.

%% byte length of a multi-byte js whitespace char ending at n, or 0
ws_tail(Bin, N, 16#A0) ->
    case ?BYTE_AT(Bin, N - 2) of 16#C2 -> 2; _ -> 0 end;
ws_tail(Bin, N, C) when N >= 3 ->
    case {?BYTE_AT(Bin, N - 3), ?BYTE_AT(Bin, N - 2), C} of
        {16#E1, 16#9A, 16#80} -> 3;
        {16#E2, 16#80, X} when X >= 16#80, X =< 16#8A; X =:= 16#A8; X =:= 16#A9;
                               X =:= 16#AF -> 3;
        {16#E2, 16#81, 16#9F} -> 3;
        {16#E3, 16#80, 16#80} -> 3;
        {16#EF, 16#BB, 16#BF} -> 3;
        _ -> 0
    end;
ws_tail(_, _, _) -> 0.
