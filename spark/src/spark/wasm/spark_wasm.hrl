-define(NULL, null).
-define(MASK32, 16#FFFFFFFF).
-define(MASK64, 16#FFFFFFFFFFFFFFFF).
-define(BOOL(Test), case Test of true -> 1; false -> 0 end).
%% each of these wants an integer without a sign of that many bits
-define(SIGNED8(A), (((A) bxor 16#80) - 16#80)).
-define(SIGNED16(A), (((A) bxor 16#8000) - 16#8000)).
-define(SIGNED32(A), (((A) bxor 16#80000000) - 16#80000000)).
-define(SIGNED64(A), (((A) bxor 16#8000000000000000) - 16#8000000000000000)).
%% in the order of their signed values
-define(FLIPPED32(A), ((A) bxor 16#80000000)).

-define(TREE, arc_tree_array_ffi).

%% what running code changes. Nobody else sees any of it until the code calls
%% something outside or ends
-record(state, {
    %% the number of the block of memory that is being written, and that block
    at = -1,
    block = none,
    %% all the blocks, as in arc's array buffers
    blocks,
    %% the numbers of those that aren't as arc wants them any more
    touched = [],
    %% in bytes
    size = 0,
    globals,
    tables,
    %% by function: {Body, Loops, Rest}, not_made or imported
    codes,
    %% arc's heap, and the next number in it
    cells,
    next_id,
    rest
}).

%% what changes less often, so that the state stays small
-record(rest, {
    %% which number in the heap is the first that brings a collection
    due,
    %% which segments of elements and data are gone, and the elements that were made
    %% before they were asked for
    segments = [],
    %% which instance runs, and what it had when that began
    entered,
    %% arc's, for when something else has to run. It's without the heap
    context
}).
%% in segments
-record(made_elements, {index, values}).
-define(ENTERED(S), (S#state.rest)#rest.entered).
