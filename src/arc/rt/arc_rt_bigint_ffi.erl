%% Integers near the largest that the machine can hold, which has about four million bits,
%% or 256 in atomvm
-module(arc_rt_bigint_ffi).
-export([within_limits/1, whole/1, whole_bigint/1, low_bits/1, low_64/1]).

-include("arc_rt_layout.hrl").

%% what Compute gives, or none if that or something on the way is too large
within_limits(Compute) ->
    try {?SOME, Compute()}
    catch
        error:system_limit -> ?NONE;
        error:overflow -> ?NONE
    end.

%% a float without its fraction. Where that is too large for atomvm this gives one that is
%% beyond anything a program can count to as well, and whose low bits are 0 too
whole(F) -> whole(F, 1 bsl 62).

%% the same to compare with a bigint
whole_bigint(F) -> whole(F, 1 bsl 255).

whole(F, Most) ->
    try trunc(F)
    catch error:overflow when F > 0 -> Most;
          error:overflow -> -Most
    end.

%% and the 32 that a typed array or a shift takes from it
low_bits(F) -> whole(F) band 16#FFFFFFFF.

%% and the 64 that one for bigints takes, as a signed integer, since atomvm puts no others
%% in a binary
low_64(N) when N >= -16#8000000000000000, N =< 16#7FFFFFFFFFFFFFFF -> N;
low_64(N) ->
    case N band 16#FFFFFFFFFFFFFFFF of
        Low when Low > 16#7FFFFFFFFFFFFFFF -> Low - 16#10000000000000000;
        Low -> Low
    end.
