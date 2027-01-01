%% a tuple with one integer for every eight pcs: the lowest line among them, then
%% four bits for each pc with how far its line is past that. Eight pcs whose lines
%% are further apart than four bits tell have a tuple of their lines instead
-module(arc_line_table_ffi).
-export([from_list/1, at/2]).

-define(OFFSETS, 32).
%% the vm keeps an integer of up to 59 bits in the word that points to it
-define(FITS(Low), Low < (1 bsl (59 - ?OFFSETS))).

from_list(Lines) -> list_to_tuple(groups(Lines)).

groups([]) -> [];
groups([A, B, C, D, E, F, G, H | Lines]) -> [group([A, B, C, D, E, F, G, H]) | groups(Lines)];
groups(Lines) -> [group(Lines)].

group(Lines) ->
    Low = lists:min(Lines),
    case lists:max(Lines) - Low < 16 of
        true when ?FITS(Low) -> (Low bsl ?OFFSETS) bor offsets(Lines, Low);
        _ -> list_to_tuple(Lines)
    end.

offsets([Line | Lines], Low) -> (Line - Low) bor (offsets(Lines, Low) bsl 4);
offsets([], _) -> 0.

%% the first pc is 1
at(Pc, Table) ->
    case element((Pc + 7) bsr 3, Table) of
        Group when is_integer(Group) ->
            (Group bsr ?OFFSETS) + ((Group bsr (((Pc - 1) band 7) bsl 2)) band 15);
        Lines -> element(((Pc - 1) band 7) + 1, Lines)
    end.
