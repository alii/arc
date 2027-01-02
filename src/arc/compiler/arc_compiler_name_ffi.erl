%% names as the scope code files them. See name_id.gleam
-module(arc_compiler_name_ffi).
-export([of_text/1, to_text/1, sorted/1, distinct/1, is_arguments/1]).

%% up to seven bytes go at the top of a 59-bit number, with their count in the
%% low three bits, so these compare as the texts do. A longer text stays itself
of_text(Text) when byte_size(Text) > 7 -> Text;
of_text(<<A:8>>) -> (A bsl 51) bor 1;
of_text(<<A:16>>) -> (A bsl 43) bor 2;
of_text(<<A:24>>) -> (A bsl 35) bor 3;
of_text(<<A:32>>) -> (A bsl 27) bor 4;
of_text(<<A:40>>) -> (A bsl 19) bor 5;
of_text(<<A:48>>) -> (A bsl 11) bor 6;
of_text(<<A:56>>) -> (A bsl 3) bor 7;
of_text(<<>>) -> 0.

to_text(Id) when is_integer(Id) ->
    Bits = (Id band 7) * 8,
    N = Id bsr (59 - Bits),
    <<N:Bits>>;
to_text(Text) -> Text.

sorted([]) -> [];
sorted([_] = Ids) -> Ids;
sorted(Ids) ->
    case lists:any(fun is_binary/1, Ids) of
        false -> lists:sort(Ids);
        true ->
            [Id || {_, Id} <- lists:sort([{to_text(Id), Id} || Id <- Ids])]
    end.

distinct(Ids) -> lists:usort(Ids).

is_arguments(<<"arguments">>) -> true;
is_arguments(_) -> false.
