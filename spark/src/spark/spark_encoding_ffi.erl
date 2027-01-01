-module(spark_encoding_ffi).
-export([encoding/1, decode/5, decode_utf8/1]).

%% What the encoding standard, https://encoding.spec.whatwg.org/, asks of
%% TextDecoder and TextEncoder. The tables are in modules of their own, which
%% the VM only loads once something needs them.

%% what a table has where there is no character
-define(HOLE, 16#FFFD).
-define(REPLACEMENT, 16#FFFD/utf8).

%% the name of the encoding that a label stands for
encoding(<<"utf-8">> = Name) -> {some, Name};
encoding(<<"utf8">>) -> {some, <<"utf-8">>};
encoding(Label) ->
    Trimmed = string:trim(Label, both, "\t\n\f\r "),
    %% only ascii, as the lower case of the kelvin sign is a k
    case spark_encoding_tables:encoding(<< <<(lower(B))>> || <<B>> <= Trimmed >>) of
        none -> none;
        Name -> {some, Name}
    end.

lower(B) when B >= $A, B =< $Z -> B + 32;
lower(B) -> B.

decode_utf8(Bytes) ->
    {ok, {Text, <<>>}} = decode(<<"utf-8">>, <<>>, Bytes, false, false),
    Text.

%% The text of Bytes with a U+FFFD for each bad sequence, or an error for one
%% when Fatal. When Stream, a sequence cut off at the end isn't bad yet: what
%% comes with the text is then the Pending of the next call. The first has <<>>
decode(Encoding, Pending, Bytes, Fatal, Stream) ->
    case run(Encoding, Pending, Bytes, Fatal, Stream) of
        bad -> {error, nil};
        {_, State} = Done when Stream; State =:= <<>> -> {ok, Done};
        {_, _} when Fatal -> {error, nil};
        {Text, _} -> {ok, {<<Text/binary, ?REPLACEMENT>>, <<>>}}
    end.

run(<<"iso-2022-jp">>, <<>>, Bytes, Fatal, Stream) ->
    iso_2022_jp(Bytes, <<"(B">>, 0, Fatal, Stream, <<>>);
run(<<"iso-2022-jp">>, <<Set:2/binary, Unused, Cut/binary>>, Bytes, Fatal, Stream) ->
    iso_2022_jp(<<Cut/binary, Bytes/binary>>, Set, Unused, Fatal, Stream, <<>>);
run(Encoding, <<>>, Bytes, Fatal, _) -> run(Encoding, Bytes, Fatal);
run(Encoding, Cut, Bytes, Fatal, _) -> run(Encoding, <<Cut/binary, Bytes/binary>>, Fatal).

run(<<"utf-8">>, Bin, Fatal) ->
    case unicode:characters_to_binary(Bin, utf8, utf8) of
        Text when is_binary(Text) -> {Text, <<>>};
        %% trying again after each bad byte would take quadratic time
        {_, Good, _} ->
            <<_:(byte_size(Good))/binary, Rest/binary>> = Bin,
            run(Rest, fun utf8/1, Fatal, Good)
    end;
run(<<"utf-16le">>, Bin, Fatal) -> run(Bin, fun utf16le/1, Fatal, <<>>);
run(<<"utf-16be">>, Bin, Fatal) -> run(Bin, fun utf16be/1, Fatal, <<>>);
run(<<"gb18030">>, Bin, Fatal) -> run(Bin, fun gb18030/1, Fatal, <<>>);
%% only an encoder tells it from gb18030
run(<<"gbk">>, Bin, Fatal) -> run(Bin, fun gb18030/1, Fatal, <<>>);
run(<<"big5">>, Bin, Fatal) -> run(Bin, fun big5/1, Fatal, <<>>);
run(<<"euc-jp">>, Bin, Fatal) -> run(Bin, fun euc_jp/1, Fatal, <<>>);
run(<<"shift_jis">>, Bin, Fatal) -> run(Bin, fun shift_jis/1, Fatal, <<>>);
run(<<"euc-kr">>, Bin, Fatal) -> run(Bin, fun euc_kr/1, Fatal, <<>>);
run(Encoding, Bin, Fatal) ->
    case ascii_length(Bin, 0) =:= byte_size(Bin) of
        true -> {Bin, <<>>};
        false -> single_byte(Bin, spark_encoding_tables:high_half(Encoding), Fatal)
    end.

%% The text of Bin and the bytes of a character that is cut off at its end. Next
%% gives the character, or some text, at the start of a binary and the bytes
%% after it. For a bad start that is bad and the bytes to go on from, and cut
%% if the binary ends too soon to tell
run(<<>>, _, _, Acc) -> {Acc, <<>>};
run(Bin, Next, Fatal, Acc) ->
    case Next(Bin) of
        {Char, Rest} when is_integer(Char) -> run(Rest, Next, Fatal, <<Acc/binary, Char/utf8>>);
        {bad, _} when Fatal -> bad;
        {bad, Rest} -> run(Rest, Next, Fatal, <<Acc/binary, ?REPLACEMENT>>);
        {Text, Rest} -> run(Rest, Next, Fatal, <<Acc/binary, Text/binary>>);
        cut -> {Acc, Bin}
    end.

%% ---- utf-8 and utf-16

utf8(<<B, _/binary>> = Bin) when B < 16#80 -> ascii(Bin);
utf8(<<Char/utf8, Rest/binary>>) -> {Char, Rest};
utf8(<<Lead>>) when Lead >= 16#C2, Lead =< 16#F4 -> cut;
%% a sequence is bad as a whole up to where it could still have gone on
utf8(<<Lead, Second, Rest/binary>>)
  when Lead >= 16#E0, Lead =< 16#F4, Second >= 16#80, Second =< 16#BF,
       Lead =/= 16#E0 orelse Second >= 16#A0, Lead =/= 16#ED orelse Second < 16#A0,
       Lead =/= 16#F0 orelse Second >= 16#90, Lead =/= 16#F4 orelse Second < 16#90 ->
    case Rest of
        <<>> -> cut;
        <<2#10:2, _:6>> when Lead >= 16#F0 -> cut;
        <<2#10:2, _:6, More/binary>> when Lead >= 16#F0 -> {bad, More};
        _ -> {bad, Rest}
    end;
utf8(<<_, Rest/binary>>) -> {bad, Rest}.

utf16le(<<Char/utf16-little, Rest/binary>>) -> {Char, Rest};
utf16le(<<_>>) -> cut;
%% the first half of a surrogate pair
utf16le(<<_, 2#110110:6, _:2>>) -> cut;
utf16le(<<_, 2#110110:6, _:2, _>>) -> cut;
utf16le(<<_:2/binary, Rest/binary>>) -> {bad, Rest}.

utf16be(<<Char/utf16-big, Rest/binary>>) -> {Char, Rest};
utf16be(<<_>>) -> cut;
utf16be(<<2#110110:6, _:10>>) -> cut;
utf16be(<<2#110110:6, _:10, _>>) -> cut;
utf16be(<<_:2/binary, Rest/binary>>) -> {bad, Rest}.

%% ---- the encodings that have ascii in them

%% all the ascii at the start
ascii(Bin) -> split_binary(Bin, ascii_length(Bin, 0)).

%% seven bytes at a time still make a small integer
ascii_length(<<Seven:56, Rest/binary>>, N) when Seven band 16#80808080808080 =:= 0 ->
    ascii_length(Rest, N + 7);
ascii_length(<<B, Rest/binary>>, N) when B < 16#80 -> ascii_length(Rest, N + 1);
ascii_length(_, N) -> N.

single_byte(Bin, High, Fatal) ->
    Text = << <<(single_byte_char(B, High))/utf8>> || <<B>> <= Bin >>,
    case Fatal andalso binary:match(Text, <<?HOLE/utf8>>) of
        {_, _} -> bad;
        _ -> {Text, <<>>}
    end.

single_byte_char(B, _) when B < 16#80 -> B;
single_byte_char(B, High) -> element(B - 127, High).

gb18030(<<B, _/binary>> = Bin) when B < 16#80 -> ascii(Bin);
gb18030(<<16#80, Rest/binary>>) -> {16#20AC, Rest};
gb18030(<<16#FF, Rest/binary>>) -> {bad, Rest};
gb18030(<<_>>) -> cut;
gb18030(<<First, Second, More/binary>> = Bin) when Second >= $0, Second =< $9 ->
    case More of
        <<Third, Fourth, Rest/binary>>
          when Third >= 16#81, Third =< 16#FE, Fourth >= $0, Fourth =< $9 ->
            Pointer = (((First - 16#81) * 10 + Second - $0) * 126 + Third - 16#81) * 10
                + Fourth - $0,
            {gb18030_char(Pointer), Rest};
        <<Third>> when Third >= 16#81, Third =< 16#FE -> cut;
        <<>> -> cut;
        _ -> pair(?HOLE, Bin)
    end;
gb18030(<<Lead, Trail, _/binary>> = Bin) ->
    Pointer = pointer(Lead - 16#81, 190, two_part_column(Trail, 16#80, 16#FE)),
    pair(char(Pointer, spark_encoding_pair_tables:gb18030()), Bin).

%% one that four bytes stand for
gb18030_char(7457) -> 16#E7C7;
gb18030_char(Pointer) when Pointer > 39419, Pointer < 189000; Pointer > 1237575 -> bad;
gb18030_char(Pointer) ->
    Ranges = spark_encoding_pair_tables:gb18030_ranges(),
    {Start, Char} = range_of(Pointer, Ranges, 1, tuple_size(Ranges)),
    Char + Pointer - Start.

%% the last range that doesn't start after the pointer
range_of(_, Ranges, At, At) -> element(At, Ranges);
range_of(Pointer, Ranges, Low, High) ->
    Mid = (Low + High + 1) div 2,
    case element(Mid, Ranges) of
        {Start, _} when Start > Pointer -> range_of(Pointer, Ranges, Low, Mid - 1);
        _ -> range_of(Pointer, Ranges, Mid, High)
    end.

big5(<<B, _/binary>> = Bin) when B < 16#80 -> ascii(Bin);
big5(<<Lead>>) when Lead >= 16#81, Lead =< 16#FE -> cut;
big5(<<Lead, Trail, Rest/binary>> = Bin) when Lead >= 16#81, Lead =< 16#FE ->
    case pointer(Lead - 16#81, 157, two_part_column(Trail, 16#A1, 16#FE)) of
        %% unicode has these four as a letter and a mark
        1133 -> {<<16#CA/utf8, 16#304/utf8>>, Rest};
        1135 -> {<<16#CA/utf8, 16#30C/utf8>>, Rest};
        1164 -> {<<16#EA/utf8, 16#304/utf8>>, Rest};
        1166 -> {<<16#EA/utf8, 16#30C/utf8>>, Rest};
        Pointer -> pair(big5_char(Pointer), Bin)
    end;
big5(<<_, Rest/binary>>) -> {bad, Rest}.

euc_kr(<<B, _/binary>> = Bin) when B < 16#80 -> ascii(Bin);
euc_kr(<<Lead>>) when Lead >= 16#81, Lead =< 16#FE -> cut;
euc_kr(<<Lead, Trail, _/binary>> = Bin) when Lead >= 16#81, Lead =< 16#FE ->
    Pointer = pointer(Lead - 16#81, 190, column(Trail, 16#41, 16#FE)),
    pair(char(Pointer, spark_encoding_pair_tables:euc_kr()), Bin);
euc_kr(<<_, Rest/binary>>) -> {bad, Rest}.

-define(IS_EUC_JP_LEAD(B), B >= 16#A1, B =< 16#FE).

euc_jp(<<B, _/binary>> = Bin) when B < 16#80 -> ascii(Bin);
euc_jp(<<16#8E, B, Rest/binary>>) when B >= 16#A1, B =< 16#DF ->
    {half_width(B - 16#A1), Rest};
euc_jp(<<16#8F, Lead, Trail, _/binary>> = Bin) when ?IS_EUC_JP_LEAD(Lead) ->
    Pointer = pointer(Lead - 16#A1, 94, column(Trail, 16#A1, 16#FE)),
    <<_, Pair/binary>> = Bin,
    pair(char(Pointer, spark_encoding_pair_tables:jis0212()), Pair);
euc_jp(<<16#8F, Lead>>) when ?IS_EUC_JP_LEAD(Lead) -> cut;
euc_jp(<<Lead, Trail, _/binary>> = Bin) when ?IS_EUC_JP_LEAD(Lead) ->
    Pointer = pointer(Lead - 16#A1, 94, column(Trail, 16#A1, 16#FE)),
    pair(char(Pointer, spark_encoding_pair_tables:jis0208()), Bin);
euc_jp(<<Lead>>) when ?IS_EUC_JP_LEAD(Lead); Lead =:= 16#8E; Lead =:= 16#8F -> cut;
euc_jp(<<Lead, _, _/binary>> = Bin) when Lead =:= 16#8E; Lead =:= 16#8F -> pair(?HOLE, Bin);
euc_jp(<<_, Rest/binary>>) -> {bad, Rest}.

shift_jis(<<B, _/binary>> = Bin) when B < 16#80 -> ascii(Bin);
shift_jis(<<16#80, Rest/binary>>) -> {16#80, Rest};
shift_jis(<<B, Rest/binary>>) when B >= 16#A1, B =< 16#DF -> {half_width(B - 16#A1), Rest};
shift_jis(<<B, Rest/binary>>) when B =:= 16#A0; B > 16#FC -> {bad, Rest};
shift_jis(<<_>>) -> cut;
shift_jis(<<Lead, Trail, Rest/binary>> = Bin) ->
    Row = if
        Lead < 16#A0 -> Lead - 16#81;
        true -> Lead - 16#C1
    end,
    case pointer(Row, 188, two_part_column(Trail, 16#80, 16#FC)) of
        %% left for what users define
        Pointer when Pointer >= 8836, Pointer =< 10715 -> {16#E000 - 8836 + Pointer, Rest};
        Pointer -> pair(char(Pointer, spark_encoding_pair_tables:jis0208()), Bin)
    end.

half_width(Katakana) -> 16#FF61 + Katakana.

%% ---- iso-2022-jp, where an escape says what the bytes after it mean

%% Set is how the last escape ended. Unused is 1 up to the first byte after one,
%% since two in a row are an error
iso_2022_jp(<<16#1B, Set:2/binary, Rest/binary>>, _, Unused, Fatal, Stream, Acc)
  when Set =:= <<"(B">>; Set =:= <<"(J">>; Set =:= <<"(I">>; Set =:= <<"$@">>; Set =:= <<"$B">> ->
    case Unused of
        0 -> iso_2022_jp(Rest, Set, 1, Fatal, Stream, Acc);
        1 when Fatal -> bad;
        1 -> iso_2022_jp(Rest, Set, 1, Fatal, Stream, <<Acc/binary, ?REPLACEMENT>>)
    end;
iso_2022_jp(<<>>, _, _, _, false, Acc) -> {Acc, <<>>};
iso_2022_jp(Bin, Set, Unused, Fatal, Stream, Acc) ->
    case iso_2022_jp_char(Set, Bin) of
        {Char, Rest} when is_integer(Char) ->
            iso_2022_jp(Rest, Set, 0, Fatal, Stream, <<Acc/binary, Char/utf8>>);
        cut when Stream -> {Acc, <<Set/binary, Unused, Bin/binary>>};
        _ when Fatal -> bad;
        {bad, Rest} -> iso_2022_jp(Rest, Set, 0, Fatal, Stream, <<Acc/binary, ?REPLACEMENT>>);
        cut ->
            <<_, Rest/binary>> = Bin,
            iso_2022_jp(Rest, Set, 0, Fatal, Stream, <<Acc/binary, ?REPLACEMENT>>)
    end.

iso_2022_jp_char(_, <<>>) -> cut;
iso_2022_jp_char(_, <<16#1B>>) -> cut;
iso_2022_jp_char(_, <<16#1B, B>>) when B =:= $(; B =:= $$ -> cut;
iso_2022_jp_char(<<"(J">>, <<16#5C, Rest/binary>>) -> {16#A5, Rest};
iso_2022_jp_char(<<"(J">>, <<16#7E, Rest/binary>>) -> {16#203E, Rest};
iso_2022_jp_char(Set, <<B, Rest/binary>>)
  when (Set =:= <<"(B">> orelse Set =:= <<"(J">>), B < 16#80,
       B =/= 16#0E, B =/= 16#0F, B =/= 16#1B ->
    {B, Rest};
iso_2022_jp_char(<<"(I">>, <<B, Rest/binary>>) when B >= 16#21, B =< 16#5F ->
    {half_width(B - 16#21), Rest};
iso_2022_jp_char(<<"$", _>>, <<Lead>>) when Lead >= 16#21, Lead =< 16#7E -> cut;
iso_2022_jp_char(<<"$", _>>, <<Lead, 16#1B, _/binary>> = Bin) when Lead >= 16#21, Lead =< 16#7E ->
    pair(?HOLE, Bin);
iso_2022_jp_char(<<"$", _>>, <<Lead, Trail, Rest/binary>>) when Lead >= 16#21, Lead =< 16#7E ->
    Pointer = pointer(Lead - 16#21, 94, column(Trail, 16#21, 16#7E)),
    case char(Pointer, spark_encoding_pair_tables:jis0208()) of
        ?HOLE -> {bad, Rest};
        Char -> {Char, Rest}
    end;
iso_2022_jp_char(_, <<_, Rest/binary>>) -> {bad, Rest}.

%% ---- pairs of bytes

%% A table has a row for each first byte and a column for each second one
pointer(_, _, none) -> none;
pointer(Row, Width, Column) -> Row * Width + Column.

column(Trail, First, Last) when Trail >= First, Trail =< Last -> Trail - First;
column(_, _, _) -> none.

%% where the second bytes are 16#40 to 16#7E and then go on from First
two_part_column(Trail, _, _) when Trail >= 16#40, Trail =< 16#7E -> Trail - 16#40;
two_part_column(Trail, First, Last) when Trail >= First, Trail =< Last -> Trail - First + 63;
two_part_column(_, _, _) -> none.

char(none, _) -> ?HOLE;
char(Pointer, Table) ->
    Skip = Pointer * 2,
    case Table of
        <<_:Skip/binary, Char:16, _/binary>> -> Char;
        _ -> ?HOLE
    end.

big5_char(none) -> ?HOLE;
big5_char(Pointer) ->
    Skip = (Pointer - 942) * 4,
    case spark_encoding_pair_tables:big5() of
        <<_:Skip/binary, Char:32, _/binary>> -> Char;
        _ -> ?HOLE
    end.

%% what Next gives for a pair. An ascii byte at the end of a bad one counts
%% again, so that it can't hide markup
pair(?HOLE, <<_, Trail, Rest/binary>>) when Trail >= 16#80 -> {bad, Rest};
pair(?HOLE, <<_, Rest/binary>>) -> {bad, Rest};
pair(Char, <<_, _, Rest/binary>>) -> {Char, Rest}.
