%% names as the scope code files them. See name_id.gleam
-module(arc_compiler_name_ffi).
-export([to_text/1, sorted/1, distinct/1, is_arguments/1, text_is_arguments/1]).

to_text(Id) when is_integer(Id) -> arc_bytecode_key_ffi:spelled(2 * Id);
to_text(Text) -> Text.

%% the numbers come first
sorted(Ids) -> lists:sort(Ids).

distinct(Ids) -> lists:usort(Ids).

%% the number of that text, which a test compares
is_arguments(Id) -> Id =:= 55051425598528103.

%% byte_size is only quick where the compiler knows that it gets a binary, and comparing
%% that first is quicker than comparing the texts
text_is_arguments(Text) when is_binary(Text), byte_size(Text) =:= 9 -> Text =:= <<"arguments">>;
text_is_arguments(_) -> false.
