%% reads and writes the text of dates, a byte at a time
-module(arc_rt_date_ffi).

-export([parse/1, iso_text/2, utc_text/3, date_text/2, clock_text/2, local_text/4,
         locale_date_text/1, locale_clock_text/1, locale_text/2]).

-define(MS_PER_DAY, 86400000).
-define(IS_DIGIT(C), C >= $0, C =< $9).
-define(TWO(A, B), ((A - $0) * 10 + B - $0)).
-define(HHMM(A, B, C, D), ((?TWO(A, B) * 60 + ?TWO(C, D)) * 60000)).
%% a word is made of whatever isn't a space from A on, line separators too
-define(IS_LETTER(C), C >= $A).
-define(IS_ASCII_LETTER(C), C >= $A, C < 16#80).
-define(IS_WIDE_SPACE(C),
        C =:= 16#A0; C =:= 16#1680; C >= 16#2000, C =< 16#200A; C =:= 16#202F;
        C =:= 16#205F; C =:= 16#3000; C =:= 16#FEFF).

%% what is known so far of a date in no standard format
-record(date, {day = [] :: [integer()],   % up to three numbers, last first
               month = none :: none | 1..12,   % if it was named
               time = [] :: [integer()],  % up to ms, last first
               half = none :: none | 0 | 12,   % hours that am or pm adds
               %% minutes from utc, or the sign and hours while the minutes may follow
               zone = none :: none | integer() | {-1 | 1, integer()}}).

%% the same rules as v8's dateparser: a text is read as the standard format as
%% far as that goes, and the rest as loose words and numbers. NUL ends it.
%% one match goes through the whole text, as long as the first clause of each
%% function matches it as a binary
-spec parse(binary()) -> {instant, integer()} | {wall_clock, integer()} | not_a_date.
parse(<<A, B, C, D, T/binary>>)
  when ?IS_DIGIT(A), ?IS_DIGIT(B), ?IS_DIGIT(C), ?IS_DIGIT(D) ->
    year(T, ?TWO(A, B) * 100 + ?TWO(C, D), 4);
parse(<<Sign, A, B, C, D, E, F, T/binary>>)
  when Sign =:= $+ orelse Sign =:= $-, ?IS_DIGIT(A), ?IS_DIGIT(B), ?IS_DIGIT(C),
       ?IS_DIGIT(D), ?IS_DIGIT(E), ?IS_DIGIT(F) ->
    case (?TWO(A, B) * 100 + ?TWO(C, D)) * 100 + ?TWO(E, F) of
        0 when Sign =:= $- -> minus_zero(T);
        Year -> year(T, sign(Sign) * Year, 6)
    end;
parse(T) -> loose(T, #date{}).

%% plus and minus are on either side of the comma
sign(C) -> $, - C.

%% there is no such year, and the digits don't count as read
minus_zero(<<C, _/binary>> = T) when ?IS_DIGIT(C) -> digits(T, 0, 6, #date{});
minus_zero(T) -> loose(T, #date{}).

year(<<$-, T/binary>>, Y, _) -> month(T, Y);
year(<<C, _/binary>> = T, Y, Length) when ?IS_DIGIT(C) -> digits(T, abs(Y), Length, #date{});
year(T, Y, _) -> time(T, Y, 1, 1, 1).

month(<<_, _, C, _/binary>> = T, Y) when ?IS_DIGIT(C) -> loose(T, #date{day = [Y]});
month(<<A, B, T/binary>>, Y)
  when ?IS_DIGIT(A), ?IS_DIGIT(B), ?TWO(A, B) >= 1, ?TWO(A, B) =< 12 ->
    case T of
        <<$-, T1/binary>> -> day(T1, Y, ?TWO(A, B));
        _ -> time(T, Y, ?TWO(A, B), 1, 2)
    end;
month(T, Y) -> loose(T, #date{day = [Y]}).

day(<<_, _, C, _/binary>> = T, Y, M) when ?IS_DIGIT(C) -> loose(T, #date{day = [M, Y]});
day(<<A, B, T/binary>>, Y, M)
  when ?IS_DIGIT(A), ?IS_DIGIT(B), ?TWO(A, B) >= 1, ?TWO(A, B) =< 31 ->
    time(T, Y, M, ?TWO(A, B), 3);
day(T, Y, M) -> loose(T, #date{day = [M, Y]}).

%% Given is how many of year, month and day the text had
time(<<C, T/binary>>, Y, M, D, _) when C =:= $T; C =:= $t -> clock(T, day_ms(Y, M, D));
time(<<>>, Y, M, D, _) -> {instant, day_ms(Y, M, D)};
time(<<0, _/binary>>, Y, M, D, _) -> {instant, day_ms(Y, M, D)};
time(T, Y, _, _, 1) -> loose(T, #date{day = [Y]});
time(T, Y, M, _, 2) -> loose(T, #date{day = [M, Y]});
time(T, Y, M, D, 3) -> loose(T, #date{day = [D, M, Y]}).

day_ms(Y, M, D) -> 'arc@internal@gregorian':days_from_civil(Y, M, D) * ?MS_PER_DAY.

%% after a T only the standard format will do
clock(<<A, B, $:, C, D, T/binary>>, Day)
  when ?IS_DIGIT(A), ?IS_DIGIT(B), ?IS_DIGIT(C), ?IS_DIGIT(D), ?TWO(C, D) =< 59 ->
    seconds(T, Day, ?HHMM(A, B, C, D));
clock(_, _) -> not_a_date.

seconds(<<$:, A, B, T/binary>>, Day, Time)
  when ?IS_DIGIT(A), ?IS_DIGIT(B), ?TWO(A, B) =< 59 ->
    fraction(T, Day, Time + ?TWO(A, B) * 1000);
seconds(T, Day, Time) -> zone(T, Day, Time).

fraction(<<$., C, T/binary>>, Day, Time) when ?IS_DIGIT(C) ->
    digits(T, C - $0, 1, {iso, Day, Time});
fraction(T, Day, Time) -> zone(T, Day, Time).

zone(<<_/binary>>, _, Time) when Time > ?MS_PER_DAY -> not_a_date;
zone(<<C, T/binary>>, Day, Time) when C =:= $Z; C =:= $z -> ended(T, Day + Time);
zone(<<Sign, A, B, $:, C, D, T/binary>>, Day, Time)
  when Sign =:= $+ orelse Sign =:= $-, ?IS_DIGIT(A), ?IS_DIGIT(B), ?IS_DIGIT(C),
       ?IS_DIGIT(D), ?TWO(A, B) =< 23, ?TWO(C, D) =< 59 ->
    ended(T, Day + Time - sign(Sign) * ?HHMM(A, B, C, D));
zone(<<Sign, A, B, C, D, T/binary>>, Day, Time)
  when Sign =:= $+ orelse Sign =:= $-, ?IS_DIGIT(A), ?IS_DIGIT(B), ?IS_DIGIT(C),
       ?IS_DIGIT(D), ?TWO(A, B) =< 23, ?TWO(C, D) =< 59 ->
    ended(T, Day + Time - sign(Sign) * ?HHMM(A, B, C, D));
zone(<<>>, Day, Time) -> {wall_clock, Day + Time};
zone(<<0, _/binary>>, Day, Time) -> {wall_clock, Day + Time};
zone(_, _, _) -> not_a_date.

ended(<<>>, Ms) -> {instant, Ms};
ended(<<0, _/binary>>, Ms) -> {instant, Ms};
ended(_, _) -> not_a_date.

%% the rest of a number, of which nine digits count after its leading zeros
digits(<<C, T/binary>>, N, Length, For) when ?IS_DIGIT(C), N < 100000000 ->
    digits(T, N * 10 + C - $0, Length + 1, For);
digits(<<C, T/binary>>, N, Length, For) when ?IS_DIGIT(C) -> digits(T, N, Length + 1, For);
digits(T, N, _, #date{} = S) -> number(T, N, S);
%% past midnight is too late by any digit, not only by a whole ms
digits(T, N, _, {iso, Day, ?MS_PER_DAY}) -> zone(T, Day, ?MS_PER_DAY + N);
digits(T, N, Length, {iso, Day, Time}) -> zone(T, Day, Time + ms(N, Length));
digits(T, N, Length, {ms, #date{time = Time} = S}) ->
    loose(T, S#date{time = full([ms(N, Length) | Time])});
digits(T, N, Length, {offset, Sign, S}) -> offset(T, N, Length, Sign, S).

ms(N, 1) -> N * 100;
ms(N, 2) -> N * 10;
ms(N, 3) -> N;
ms(N, Length) when Length > 9 -> N div 1000000;
ms(N, Length) -> ms(N div 10, Length - 1).

loose(<<>>, S) -> finish(S);
loose(<<0, _/binary>>, S) -> finish(S);
loose(<<C, T/binary>>, S) when ?IS_DIGIT(C) -> digits(T, C - $0, 1, S);
loose(<<C, _/binary>> = T, S) when ?IS_ASCII_LETTER(C) -> word(T, 0, 0, S);
loose(<<C/utf8, T/binary>>, S) when ?IS_WIDE_SPACE(C) -> loose(T, S);
loose(<<C, _/binary>> = T, S) when ?IS_LETTER(C) -> word(T, 0, 0, S);
loose(<<C, T/binary>>, #date{time = Time, zone = Zone} = S)
  when C =:= $+ orelse C =:= $-, Time =/= [] orelse Zone =:= 0 ->
    digits(T, 0, 0, {offset, sign(C), S});
loose(<<C, _/binary>>, #date{day = Day, time = Time})
  when C =:= $+ orelse C =:= $- orelse C =:= $), Day =/= [] orelse Time =/= [] ->
    not_a_date;
loose(<<$(, T/binary>>, S) -> comment(T, 1, S);
loose(<<_, T/binary>>, S) -> loose(T, S).

comment(<<$), T/binary>>, 1, S) -> loose(T, S);
comment(<<$), T/binary>>, Depth, S) -> comment(T, Depth - 1, S);
comment(<<$(, T/binary>>, Depth, S) -> comment(T, Depth + 1, S);
comment(<<C, T/binary>>, Depth, S) when C =/= 0 -> comment(T, Depth, S);
comment(_, _, S) -> finish(S).

%% a number and what comes after it. The time takes it before a colon or a dot
number(<<"::", T/binary>>, N, #date{time = []} = S) -> loose(T, S#date{time = [0, N]});
number(<<"::", _/binary>>, _, _) -> not_a_date;
number(<<$:, _/binary>>, _, #date{time = [_, _, _, _]}) -> not_a_date;
number(<<$:, T/binary>>, N, #date{time = Time} = S) -> loose(T, S#date{time = [N | Time]});
number(<<$., T/binary>>, N, #date{time = Time} = S) ->
    case fits_time(Time, N) of
        true -> before_ms(T, S#date{time = [N | Time]});
        false -> plain_number(T, N, S)
    end;
number(T, N, S) -> plain_number(T, N, S).

before_ms(<<C, T/binary>>, S) when ?IS_DIGIT(C) -> digits(T, C - $0, 1, {ms, S});
before_ms(_, _) -> not_a_date.

plain_number(<<T/binary>>, N, #date{zone = {Sign, Hours}} = S) when N =< 59 ->
    loose(T, S#date{zone = Sign * (Hours * 60 + N)});
plain_number(T, N, #date{day = Day, time = Time} = S) ->
    case fits_time(Time, N) of
        true ->
            case may_follow_time(T) of
                true -> loose(T, S#date{time = full([N | Time])});
                false -> not_a_date
            end;
        false when length(Day) =:= 3 -> not_a_date;
        false -> past_minus(T, S#date{day = [N | Day]})
    end.

%% whether the time has begun and can go on with this number
fits_time([_], N) -> N =< 59;
fits_time([_, _], N) -> N =< 59;
fits_time([_, _, _], N) -> N =< 999;
fits_time(_, _) -> false.

%% nothing can follow the last number of a time, and a fifth is dropped
full([_, _, _, _] = Time) -> Time;
full([_, _, _, _, _] = Time) -> tl(Time);
full(Time) -> full([0 | Time]).

may_follow_time(<<>>) -> true;
may_follow_time(<<C, _/binary>>) when C =:= 0; C =:= $+; C =:= $-; C =:= $\s; C >= $\t, C =< $\r ->
    true;
may_follow_time(<<C, T/binary>>) when C =:= $Z; C =:= $z -> not starts_word(T);
may_follow_time(<<C/utf8, _/binary>>) when ?IS_WIDE_SPACE(C) -> true;
may_follow_time(_) -> false.

starts_word(<<C/utf8, _/binary>>) when ?IS_WIDE_SPACE(C) -> false;
starts_word(<<C, _/binary>>) -> ?IS_LETTER(C);
starts_word(<<>>) -> false.

past_minus(<<$-, T/binary>>, S) -> loose(T, S);
past_minus(T, S) -> loose(T, S).

%% Key is the word's first three letters in lower case
word(<<C, T/binary>>, Key, Length, S) when ?IS_ASCII_LETTER(C), Length < 3 ->
    word(T, Key * 256 + (C bor 32), Length + 1, S);
word(<<C, T/binary>>, Key, Length, S) when ?IS_ASCII_LETTER(C) -> word(T, Key, Length + 1, S);
word(<<C/utf8, _/binary>> = T, Key, Length, S) when ?IS_WIDE_SPACE(C) ->
    named(T, keyword(Key, Length), S);
word(<<C, T/binary>>, _, Length, S) when ?IS_LETTER(C), Length < 3 -> word(T, 0, 4, S);
word(<<C, T/binary>>, Key, Length, S) when ?IS_LETTER(C) -> word(T, Key, Length + 1, S);
word(T, Key, Length, S) -> named(T, keyword(Key, Length), S).

named(<<T/binary>>, {month, M}, S) -> past_minus(T, S#date{month = M});
named(T, {half, Hours}, #date{time = [_ | _]} = S) -> loose(T, S#date{half = Hours});
named(T, Word, #date{day = Day, time = Time} = S) when Day =/= []; Time =/= [] ->
    case Word of
        {zone, Hours} -> loose(T, S#date{zone = Hours * 60});
        _ -> not_a_date
    end;
named(<<C, _/binary>>, _, _) when ?IS_DIGIT(C) -> not_a_date;
named(T, _, S) -> loose(T, S).

-define(KEY(A, B), (A * 256 + B)).
-define(KEY(A, B, C), (?KEY(A, B) * 256 + C)).

%% only the name of a month may run on
keyword(?KEY($j, $a, $n), _) -> {month, 1};
keyword(?KEY($f, $e, $b), _) -> {month, 2};
keyword(?KEY($m, $a, $r), _) -> {month, 3};
keyword(?KEY($a, $p, $r), _) -> {month, 4};
keyword(?KEY($m, $a, $y), _) -> {month, 5};
keyword(?KEY($j, $u, $n), _) -> {month, 6};
keyword(?KEY($j, $u, $l), _) -> {month, 7};
keyword(?KEY($a, $u, $g), _) -> {month, 8};
keyword(?KEY($s, $e, $p), _) -> {month, 9};
keyword(?KEY($o, $c, $t), _) -> {month, 10};
keyword(?KEY($n, $o, $v), _) -> {month, 11};
keyword(?KEY($d, $e, $c), _) -> {month, 12};
keyword(_, Length) when Length > 3 -> other;
keyword(?KEY($a, $m), _) -> {half, 0};
keyword(?KEY($p, $m), _) -> {half, 12};
keyword($z, _) -> {zone, 0};
keyword(?KEY($u, $t), _) -> {zone, 0};
keyword(?KEY($u, $t, $c), _) -> {zone, 0};
keyword(?KEY($g, $m, $t), _) -> {zone, 0};
keyword(?KEY($c, $d, $t), _) -> {zone, -5};
keyword(?KEY($c, $s, $t), _) -> {zone, -6};
keyword(?KEY($e, $d, $t), _) -> {zone, -4};
keyword(?KEY($e, $s, $t), _) -> {zone, -5};
keyword(?KEY($m, $d, $t), _) -> {zone, -6};
keyword(?KEY($m, $s, $t), _) -> {zone, -7};
keyword(?KEY($p, $d, $t), _) -> {zone, -7};
keyword(?KEY($p, $s, $t), _) -> {zone, -8};
keyword(_, _) -> other.

%% a plus or minus after a time or UTC, which may have no digits before a colon
offset(<<$:, T/binary>>, N, _, Sign, S) -> loose(T, S#date{zone = {Sign, N}});
offset(T, N, Length, Sign, S) when Length =:= 1; Length =:= 2 ->
    loose(T, S#date{zone = Sign * N * 60});
offset(T, N, Length, Sign, S) when Length =:= 3; Length =:= 4 ->
    loose(T, S#date{zone = Sign * (N div 100 * 60 + N rem 100)});
offset(_, _, _, _, _) -> not_a_date.

finish(#date{day = []}) -> not_a_date;
finish(#date{day = [A]} = S) -> finish(S#date{day = [1, A]});
finish(#date{day = [B, A]} = S) -> finish(S#date{day = [1, B, A]});
finish(#date{day = [C, B, A], month = Month, time = Time, half = Half, zone = Zone}) ->
    IsDay = A >= 1 andalso A =< 31,
    Day = case Month of
        none when IsDay -> loose_day(C, A, B);
        none -> loose_day(A, B, C);
        _ when IsDay -> loose_day(B, Month, A);
        _ -> loose_day(A, Month, B)
    end,
    case loose_time(full(Time), Half) of
        Ms when is_integer(Ms), is_integer(Day) -> in_zone(Day + Ms, Zone);
        _ -> not_a_date
    end.

loose_day(Y, M, D) when Y >= 0, Y =< 49 -> valid_day(Y + 2000, M, D);
loose_day(Y, M, D) when Y >= 50, Y =< 99 -> valid_day(Y + 1900, M, D);
loose_day(Y, M, D) -> valid_day(Y, M, D).

valid_day(Y, M, D) when M >= 1, M =< 12, D >= 1, D =< 31 -> day_ms(Y, M, D);
valid_day(_, _, _) -> none.

loose_time([0, 0, 0, 24], none) -> ?MS_PER_DAY;
loose_time([Ms, S, Mi, H], none) when H =< 23, Mi =< 59, S =< 59, Ms =< 999 ->
    ((H * 60 + Mi) * 60 + S) * 1000 + Ms;
loose_time([Ms, S, Mi, H], Half) when is_integer(Half), H =< 12 ->
    loose_time([Ms, S, Mi, H rem 12 + Half], none);
loose_time(_, _) -> none.

in_zone(Ms, none) -> {wall_clock, Ms};
in_zone(Ms, {Sign, Hours}) -> in_zone(Ms, Sign * Hours * 60);
%% v8 keeps the seconds in an int
in_zone(_, Minutes) when abs(Minutes) * 60 > 16#7FFFFFFF -> not_a_date;
in_zone(Ms, Minutes) -> {instant, Ms - Minutes * 60000}.

-define(PAD2(N), (N div 10 + $0), (N rem 10 + $0)).
-define(CLOCK(Ms), ?PAD2(Ms div 3600000), $:, ?PAD2(Ms div 60000 rem 60), $:,
        ?PAD2(Ms div 1000 rem 60)).

%% Ms is the time in the day here and below. A text whose first part has a size
%% is made as it stays, where adding to a part would leave room for more
iso_text({civil_date, Y, M, D}, Ms) when Y >= 0, Y =< 9999 ->
    <<?PAD2(Y div 100), ?PAD2(Y rem 100), $-, ?PAD2(M), $-, ?PAD2(D), $T, ?CLOCK(Ms), $.,
      (Ms rem 1000 div 100 + $0), ?PAD2(Ms rem 100), $Z>>;
iso_text({civil_date, Y, M, D}, Ms) ->
    Sign = if Y < 0 -> $-; true -> $+ end,
    Short = iso_text({civil_date, abs(Y) rem 10000, M, D}, Ms),
    <<Sign, ?PAD2(abs(Y) div 10000), Short/binary>>.

utc_text(Weekday, {civil_date, Y, M, D}, Ms) ->
    <<(weekday(Weekday)):3/binary, ", ", ?PAD2(D), $\s, (month_name(M))/binary, $\s,
      (year_text(Y))/binary, $\s, ?CLOCK(Ms), " GMT">>.

date_text(Weekday, {civil_date, Y, M, D}) ->
    <<(weekday(Weekday)):3/binary, $\s, (month_name(M))/binary, $\s, ?PAD2(D), $\s,
      (year_text(Y))/binary>>.

clock_text(Ms, Offset) ->
    Sign = if Offset < 0 -> $-; true -> $+ end,
    <<?CLOCK(Ms), " GMT", Sign, ?PAD2(abs(Offset) div 60), ?PAD2(abs(Offset) rem 60)>>.

local_text(Weekday, Date, Ms, Offset) ->
    Day = date_text(Weekday, Date),
    <<Day:(byte_size(Day))/binary, $\s, (clock_text(Ms, Offset))/binary>>.

%% as en-US has them
locale_date_text({civil_date, Y, M, D}) ->
    Month = integer_to_binary(M),
    <<Month:(byte_size(Month))/binary, $/, (integer_to_binary(D))/binary, $/,
      (integer_to_binary(Y))/binary>>.

locale_clock_text(Ms) ->
    Hours = Ms div 3600000,
    Hour = integer_to_binary((Hours + 11) rem 12 + 1),
    Half = if Hours < 12 -> $A; true -> $P end,
    <<Hour:(byte_size(Hour))/binary, $:, ?PAD2(Ms div 60000 rem 60), $:,
      ?PAD2(Ms div 1000 rem 60), $\s, Half, $M>>.

locale_text(Date, Ms) ->
    Day = locale_date_text(Date),
    <<Day:(byte_size(Day))/binary, ", ", (locale_clock_text(Ms))/binary>>.

year_text(Y) when Y < 0 -> <<$-, (year_text(-Y))/binary>>;
year_text(Y) when Y =< 9999 -> <<?PAD2(Y div 100), ?PAD2(Y rem 100)>>;
year_text(Y) -> integer_to_binary(Y).

weekday(N) ->
    element(N + 1, {<<"Sun">>, <<"Mon">>, <<"Tue">>, <<"Wed">>, <<"Thu">>, <<"Fri">>, <<"Sat">>}).

month_name(N) ->
    element(N, {<<"Jan">>, <<"Feb">>, <<"Mar">>, <<"Apr">>, <<"May">>, <<"Jun">>, <<"Jul">>,
                <<"Aug">>, <<"Sep">>, <<"Oct">>, <<"Nov">>, <<"Dec">>}).
