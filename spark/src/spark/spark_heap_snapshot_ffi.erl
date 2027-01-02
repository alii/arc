-module(spark_heap_snapshot_ffi).
-export([is_private_name/1]).

%% a variable can hold the name of a class's private field
is_private_name({private, _, _}) -> true;
is_private_name(_) -> false.
