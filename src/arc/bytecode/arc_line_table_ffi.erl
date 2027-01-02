%% a tuple with one integer for every eight pcs: the lowest line among them, then
%% four bits for each pc with how far its line is past that. Eight pcs whose lines
%% are further apart than four bits tell have a tuple of their lines instead
-module(arc_line_table_ffi).
-export([from_list/1, at/2]).

-define(OFFSETS, 32).
%% the vm keeps an integer of up to 59 bits in the word that points to it
-define(FITS(Low), Low < (1 bsl (59 - ?OFFSETS))).

from_list(Lines) -> list_to_tuple(groups(Lines)).

%% most ops are on the line of the one before
groups([A, A, A, A, A, A, A, A | Lines]) when ?FITS(A) -> [A bsl ?OFFSETS | groups(Lines)];
groups([A, B, C, D, E, F, G, H | Lines]) -> [group(A, B, C, D, E, F, G, H) | groups(Lines)];
groups([]) -> [];
groups(Lines) ->
    Low = lists:min(Lines),
    case lists:max(Lines) - Low < 16 of
        true when ?FITS(Low) -> [(Low bsl ?OFFSETS) bor offsets(Lines, Low)];
        _ -> [list_to_tuple(Lines)]
    end.

offsets([Line | Lines], Low) -> (Line - Low) bor (offsets(Lines, Low) bsl 4);
offsets([], _) -> 0.

group(A, B, C, D, E, F, G, H) ->
    Low = min(min(min(A, B), min(C, D)), min(min(E, F), min(G, H))),
    {A1, B1, C1, D1, E1, F1, G1, H1} =
        {A - Low, B - Low, C - Low, D - Low, E - Low, F - Low, G - Low, H - Low},
    case A1 bor B1 bor C1 bor D1 bor E1 bor F1 bor G1 bor H1 of
        Far when Far < 16, ?FITS(Low) ->
            (Low bsl ?OFFSETS) bor A1 bor (B1 bsl 4) bor (C1 bsl 8) bor (D1 bsl 12)
                bor (E1 bsl 16) bor (F1 bsl 20) bor (G1 bsl 24) bor (H1 bsl 28);
        _ -> {A, B, C, D, E, F, G, H}
    end.

%% the first pc is 1
at(Pc, Table) ->
    case element((Pc + 7) bsr 3, Table) of
        Group when is_integer(Group) ->
            (Group bsr ?OFFSETS) + ((Group bsr (((Pc - 1) band 7) bsl 2)) band 15);
        Lines -> element(((Pc - 1) band 7) + 1, Lines)
    end.
