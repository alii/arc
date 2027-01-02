%% the whatwg url pattern standard, up to the regular expressions it matches with
%% https://urlpattern.spec.whatwg.org/
%%
%% ada, which node has it from, departs from the standard here and there. We do
%% as ada does, and say so where that is
%%
%% a url or a pattern by parts is a map from the names of its parts to text
-module(spark_url_pattern_ffi).
-export([protocol/1, split/2, fill/1, read_url/2, read_parts/1, compile/4]).

%% type: text | regexp | segment (up to the next delimiter) | wildcard
%% modifier: "" | "?" | "*" | "+"
-record(part, {type, value = <<>>, modifier = "", name = <<>>,
               prefix = <<>>, suffix = <<>>}).

%% delimiter ends a segment, and prefix is a character that belongs to the
%% group after it. encode turns text into what a url would have there. pending
%% is the text since the last part
-record(st, {delimiter = "", prefix = "", encode, pending = [],
             next_number = 0, parts = []}).

-define(IS_ALPHA(C), ((C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z))).
-define(IS_DIGIT(C), (C >= $0 andalso C =< $9)).
-define(IS_HEX(C), (?IS_DIGIT(C) orelse (C >= $a andalso C =< $f) orelse (C >= $A andalso C =< $F))).

%% a token that stands for its one character and nothing else
-define(IS_PLAIN(Type), (Type =:= char orelse Type =:= escaped orelse Type =:= invalid)).

catching(Run) ->
    try {ok, Run()}
    catch throw:failure -> {error, nil}
    end.

%% ---- patterns written as one string, like "https://*.example.com/:page"

%% the protocol of one, or {error, nil} if it's relative. What the rest means
%% depends on whether this matches a special scheme
protocol(Input) ->
    case until(":", tokenize(unicode:characters_to_list(Input), lenient)) of
        {_, [{'end', _}]} -> {error, nil};
        {Protocol, _} -> {ok, Protocol}
    end.

split(Input, Special) ->
    Tokens = tokenize(unicode:characters_to_list(Input), lenient),
    Parts = case until(":", Tokens) of
        {_, [{'end', _}]} ->
            relative(Tokens);
        {Protocol, [_, {A, "/"}, {B, "/"} | Rest]} when ?IS_PLAIN(A), ?IS_PLAIN(B) ->
            authority(Rest, Special, #{protocol => Protocol});
        {Protocol, [_ | Rest]} when Special ->
            authority(Rest, Special, #{protocol => Protocol});
        {Protocol, [_ | Rest]} ->
            path(Rest, #{protocol => Protocol, hostname => <<>>})
    end,
    %% who gives no port means the default one
    case Parts of
        #{hostname := _} -> maps:merge(#{port => <<>>}, Parts);
        _ -> Parts
    end.

relative([{Type, "#"} | Rest]) when ?IS_PLAIN(Type) -> #{hash => text(Rest)};
relative([{_, "?"} | Rest]) -> search(Rest, #{});
relative(Tokens) -> path(Tokens, #{}).

authority(Tokens, Special, Parts) ->
    case until("@/?#", Tokens) of
        {_, [{_, "@"} | _]} ->
            case until(":@", Tokens) of
                {Username, [{_, ":"} | Rest]} ->
                    {Password, [_ | Rest1]} = until("@", Rest),
                    host(Rest1, Special, Parts#{username => Username, password => Password});
                {Username, [_ | Rest]} ->
                    host(Rest, Special, Parts#{username => Username})
            end;
        _ ->
            host(Tokens, Special, Parts)
    end.

host(Tokens, Special, Parts) ->
    case until([port | "/?#"], Tokens) of
        {Hostname, [{_, ":"} | Rest]} ->
            {Port, Rest1} = until("/?#", Rest),
            after_host(Rest1, Special, Parts#{hostname => Hostname, port => Port});
        {Hostname, Rest} ->
            after_host(Rest, Special, Parts#{hostname => Hostname})
    end.

after_host([{'end', _}], _, Parts) -> Parts;
after_host([{_, "/"} | _] = Tokens, _, Parts) -> path(Tokens, Parts);
after_host(Tokens, true, Parts) -> after_path(Tokens, Parts#{pathname => <<"/">>});
after_host(Tokens, false, Parts) -> after_path(Tokens, Parts#{pathname => <<>>}).

path(Tokens, Parts) ->
    {Pathname, Rest} = until("?#", Tokens),
    after_path(Rest, Parts#{pathname => Pathname}).

after_path([{'end', _}], Parts) -> Parts;
after_path([{_, "?"} | Rest], Parts) -> search(Rest, Parts);
after_path([{_, "#"} | Rest], Parts) -> Parts#{search => <<>>, hash => text(Rest)}.

search(Tokens, Parts) ->
    case until("#", Tokens) of
        {Search, [{'end', _}]} -> Parts#{search => Search};
        {Search, [_ | Rest]} -> Parts#{search => Search, hash => text(Rest)}
    end.

%% splits tokens at the first that is one of these characters by itself and not
%% in a {group}, into the text before it and the tokens from it on. `port` is a
%% ":" that isn't in the brackets of an ipv6 address
until(Stops, Tokens) -> until(Stops, Tokens, [], 0, 0).

until(_, [{'end', _}] = Tokens, Before, _, _) ->
    {text(lists:reverse(Before)), Tokens};
until(Stops, [{open, _} = Token | Rest], Before, Depth, Brackets) ->
    until(Stops, Rest, [Token | Before], Depth + 1, Brackets);
until(Stops, [{close, _} = Token | Rest], Before, Depth, Brackets) when Depth > 0 ->
    until(Stops, Rest, [Token | Before], Depth - 1, Brackets);
until(Stops, [Token | Rest], Before, Depth, Brackets) when Depth > 0 ->
    until(Stops, Rest, [Token | Before], Depth, Brackets);
until(Stops, [{_, Value} = Token | Rest] = Tokens, Before, 0, Brackets) ->
    Plain = is_plain(Token, Before),
    Stop = Plain andalso (lists:member(hd(Value), Stops)
                          orelse (Value =:= ":" andalso Brackets =:= 0
                                  andalso lists:member(port, Stops))),
    case Stop of
        true -> {text(lists:reverse(Before)), Tokens};
        false when Plain, Value =:= "[" -> until(Stops, Rest, [Token | Before], 0, Brackets + 1);
        false when Plain, Value =:= "]" -> until(Stops, Rest, [Token | Before], 0, Brackets - 1);
        false -> until(Stops, Rest, [Token | Before], 0, Brackets)
    end.

%% a "?" is the start of a search, unless it can modify what's before it
is_plain({modifier, "?"}, [{Type, _} | _]) ->
    not lists:member(Type, [name, regexp, close, asterisk]);
is_plain({modifier, "?"}, []) -> true;
is_plain({Type, _}, _) -> ?IS_PLAIN(Type).

%% what tokens were read from
text(Tokens) -> unicode:characters_to_binary([source(Token) || Token <- Tokens]).

source({escaped, Value}) -> [$\\ | Value];
source({name, Value}) -> [$: | Value];
source({regexp, Value}) -> [$(, Value, $)];
source({_, Value}) -> Value.

%% ---- tokens

%% what isn't a pattern is a failure when strict, and an `invalid` character
%% when lenient
tokenize([], _) -> [{'end', ""}];
tokenize([$* | Rest], Policy) -> [{asterisk, "*"} | tokenize(Rest, Policy)];
tokenize([C | Rest], Policy) when C =:= $+; C =:= $? ->
    [{modifier, [C]} | tokenize(Rest, Policy)];
tokenize([$\\, C | Rest], Policy) -> [{escaped, [C]} | tokenize(Rest, Policy)];
tokenize([${ | Rest], Policy) -> [{open, "{"} | tokenize(Rest, Policy)];
tokenize([$} | Rest], Policy) -> [{close, "}"} | tokenize(Rest, Policy)];
tokenize([$:, C | Rest], Policy) ->
    case is_name_start(C) of
        true ->
            {Name, Rest1} = lists:splitwith(fun is_name_part/1, Rest),
            [{name, [C | Name]} | tokenize(Rest1, Policy)];
        false -> invalid([$:, C | Rest], Policy)
    end;
tokenize([$( | Rest] = Chars, Policy) ->
    case regexp(Rest) of
        {Source, Rest1} -> [{regexp, Source} | tokenize(Rest1, Policy)];
        none -> invalid(Chars, Policy)
    end;
tokenize([C | _] = Chars, Policy) when C =:= $\\; C =:= $: -> invalid(Chars, Policy);
tokenize([C | Rest], Policy) -> [{char, [C]} | tokenize(Rest, Policy)].

invalid(_, strict) -> throw(failure);
invalid([C | Rest], lenient) -> [{invalid, [C]} | tokenize(Rest, lenient)].

is_name_start(C) ->
    ?IS_ALPHA(C) orelse C =:= $_ orelse C =:= $$
        orelse (C > 127 andalso arc_unicode_ffi:is_id_start(C)).

%% U+200C and U+200D join letters in some scripts
is_name_part(C) ->
    ?IS_ALPHA(C) orelse ?IS_DIGIT(C) orelse C =:= $_ orelse C =:= $$
        orelse C =:= 16#200C orelse C =:= 16#200D
        orelse (C > 127 andalso arc_unicode_ffi:is_id_continue(C)).

%% a regular expression up to the ")" that ends it. It has to be ascii, and
%% cannot have capturing groups of its own
regexp([C | _]) when C =:= $?; C =:= $) -> none;
regexp(Chars) -> regexp(Chars, [], 1).

regexp([$\\, C | Rest], Seen, Depth) when C < 128 -> regexp(Rest, [C, $\\ | Seen], Depth);
regexp([$) | Rest], Seen, 1) -> {lists:reverse(Seen), Rest};
regexp([$) | Rest], Seen, Depth) -> regexp(Rest, [$) | Seen], Depth - 1);
regexp([$(, $? | Rest], Seen, Depth) -> regexp(Rest, [$?, $( | Seen], Depth + 1);
regexp([C | Rest], Seen, Depth) when C < 128, C =/= $\\, C =/= $( ->
    regexp(Rest, [C | Seen], Depth);
regexp(_, _, _) -> none.

%% ---- parts

parse(Input, St) ->
    parse_tokens(tokenize(unicode:characters_to_list(Input), strict), St).

parse_tokens([{'end', _}], St) ->
    lists:reverse((flush(St))#st.parts);
parse_tokens([{char, [C]} | Rest], #st{prefix = Prefix} = St) ->
    case group(Rest) of
        {none, _} -> parse_tokens(Rest, pend([C], St));
        {Group, Rest1} when [C] =:= Prefix -> add([C], Group, "", Rest1, St);
        {Group, Rest1} -> add("", Group, "", Rest1, pend([C], St))
    end;
parse_tokens([{escaped, Value} | Rest], St) ->
    parse_tokens(Rest, pend(Value, St));
parse_tokens([{open, _} | Rest], St) ->
    {Prefix, Rest1} = take_text(Rest),
    {Group, Rest2} = group(Rest1),
    {Suffix, Rest3} = take_text(Rest2),
    case Rest3 of
        [{close, _} | Rest4] -> add(Prefix, Group, Suffix, Rest4, St);
        _ -> throw(failure)
    end;
parse_tokens(Tokens, St) ->
    case group(Tokens) of
        {none, _} -> throw(failure);
        {Group, Rest} -> add("", Group, "", Rest, St)
    end.

%% ":name", ":name(regexp)", "(regexp)" and "*", the last two without a name
group([{name, Name}, {regexp, Source} | Rest]) -> {{Name, Source}, Rest};
group([{name, Name} | Rest]) -> {{Name, segment}, Rest};
group([{regexp, Source} | Rest]) -> {{none, Source}, Rest};
group([{asterisk, _} | Rest]) -> {{none, ".*"}, Rest};
group(Tokens) -> {none, Tokens}.

take_text(Tokens) ->
    {Text, Rest} = lists:splitwith(fun({Type, _}) -> Type =:= char orelse Type =:= escaped end, Tokens),
    {lists:append([Value || {_, Value} <- Text]), Rest}.

pend(Chars, #st{pending = Pending} = St) ->
    St#st{pending = lists:reverse(Chars, Pending)}.

%% makes a part of the pending text
flush(#st{pending = []} = St) -> St;
flush(#st{pending = Pending, encode = Encode} = St) ->
    push(#part{type = text, value = Encode(lists:reverse(Pending))}, St#st{pending = []}).

push(Part, #st{parts = Parts} = St) -> St#st{parts = [Part | Parts]}.

%% adds what was read and the modifier after it, then reads on
add(Prefix, Group, Suffix, [{Type, Modifier} | Rest], St)
  when Type =:= modifier; Type =:= asterisk ->
    parse_tokens(Rest, add_part(Prefix, Group, Suffix, Modifier, St));
add(Prefix, Group, Suffix, Rest, St) ->
    parse_tokens(Rest, add_part(Prefix, Group, Suffix, "", St)).

%% "{text}" is like the text alone
add_part(Text, none, _, "", St) -> pend(Text, St);
add_part("", none, _, _, St) -> flush(St);
add_part(Text, none, _, Modifier, #st{encode = Encode} = St) ->
    Flushed = flush(St),
    push(#part{type = text, value = Encode(Text), modifier = Modifier}, Flushed);
add_part(Prefix, {Name, Source}, Suffix, Modifier, #st{encode = Encode} = St) ->
    {Type, Value} = case Source =:= segment orelse Source =:= segment_source(St) of
        true -> {segment, <<>>};
        false when Source =:= ".*" -> {wildcard, <<>>};
        false -> {regexp, list_to_binary(Source)}
    end,
    {Key, Named} = name(Name, flush(St)),
    lists:keymember(Key, #part.name, Named#st.parts) andalso throw(failure),
    push(#part{type = Type, value = Value, modifier = Modifier, name = Key,
               prefix = Encode(Prefix), suffix = Encode(Suffix)},
         Named).

name(none, #st{next_number = Number} = St) ->
    {integer_to_binary(Number), St#st{next_number = Number + 1}};
name(Name, St) ->
    {unicode:characters_to_binary(Name), St}.

segment_source(#st{delimiter = Delimiter}) ->
    "[^" ++ escape_regexp(Delimiter) ++ "]+?".

%% ---- what a part of a pattern compiles to

%% {ok, {Pattern, Matcher, Names, HasRegexpGroups}}, where the matcher is
%% `anything`, {text, Text} or {regexp, Source}
compile(Name, Text, Special, IgnoreCase) ->
    catching(fun() ->
        St = state(Name, Text, Special),
        Parts = parse(Text, St),
        {iolist_to_binary(pattern(none, Parts, St)),
         matcher(Parts, IgnoreCase, St),
         [Group || #part{name = Group} <- Parts, Group =/= <<>>],
         lists:keymember(regexp, #part.type, Parts)}
    end).

state(hostname, Text, _) ->
    Encode = case Text of
        <<$[, _, _/binary>> -> fun ipv6/1;
        <<C, $[, _/binary>> when C =:= ${; C =:= $\\ -> fun ipv6/1;
        _ -> fun(Value) -> encode(hostname, Value) end
    end,
    #st{delimiter = ".", encode = Encode};
state(pathname, _, true) ->
    #st{delimiter = "/", prefix = "/", encode = fun(Value) -> encode(pathname, Value) end};
state(pathname, _, false) ->
    #st{encode = fun(Value) -> encode(opaque_pathname, Value) end};
state(Name, _, _) ->
    #st{encode = fun(Value) -> encode(Name, Value) end}.

matcher([], _, _) -> {text, <<>>};
matcher([#part{type = text, value = Value, modifier = ""}], false, _) -> {text, Value};
matcher([#part{type = wildcard, modifier = "", prefix = <<>>, suffix = <<>>}], _, _) -> anything;
matcher(Parts, _, St) ->
    {regexp, iolist_to_binary([$^, [part_regexp(Part, St) || Part <- Parts], $$])}.

part_regexp(#part{type = text, value = Value, modifier = ""}, _) ->
    escape_regexp(Value);
part_regexp(#part{type = text, value = Value, modifier = Modifier}, _) ->
    ["(?:", escape_regexp(Value), ")", Modifier];
part_regexp(#part{modifier = Modifier, prefix = <<>>, suffix = <<>>} = Part, St)
  when Modifier =:= ""; Modifier =:= "?" ->
    ["(", group_source(Part, St), ")", Modifier];
part_regexp(#part{modifier = Modifier, prefix = <<>>, suffix = <<>>} = Part, St) ->
    ["((?:", group_source(Part, St), ")", Modifier, ")"];
part_regexp(#part{modifier = Modifier} = Part, St) ->
    Prefix = escape_regexp(Part#part.prefix),
    Suffix = escape_regexp(Part#part.suffix),
    Source = group_source(Part, St),
    case Modifier =:= "" orelse Modifier =:= "?" of
        true -> ["(?:", Prefix, "(", Source, ")", Suffix, ")", Modifier];
        false ->
            %% the group has what's between the first prefix and the last suffix
            ["(?:", Prefix, "((?:", Source, ")(?:", Suffix, Prefix, "(?:", Source, "))*)",
             Suffix, ")", case Modifier of "*" -> "?"; "+" -> "" end]
    end.

group_source(#part{type = segment}, St) -> segment_source(St);
%% an optional group that matches nothing has to be undefined. Arc gives an
%% empty one for "(.*)?", and "(.+)?" means the same
group_source(#part{type = wildcard, modifier = "?", prefix = <<>>, suffix = <<>>}, _) -> ".+";
group_source(#part{type = wildcard}, _) -> ".*";
group_source(#part{type = regexp, value = Value}, _) -> Value.

escape_regexp(Text) -> escape(Text, ".+*?^${}()[]|/\\").

%% ---- parts written as a pattern again

pattern(_, [], _) -> [];
pattern(_, [#part{type = text, value = Value, modifier = ""} = Part | Rest], St) ->
    [escape_pattern(Value) | pattern(Part, Rest, St)];
pattern(_, [#part{type = text, value = Value, modifier = Modifier} = Part | Rest], St) ->
    [${, escape_pattern(Value), $}, Modifier | pattern(Part, Rest, St)];
pattern(Previous, [#part{type = Type, prefix = Prefix, suffix = Suffix} = Part | Rest], St) ->
    Named = not ?IS_DIGIT(binary:first(Part#part.name)),
    Grouped = Suffix =/= <<>>
        %% not in the standard: only looks at the first character
        orelse (Prefix =/= <<>> andalso [binary:first(Prefix)] =/= St#st.prefix)
        orelse (Named andalso runs_on(Part, Rest))
        orelse (Prefix =:= <<>> andalso takes_prefix(Previous, St)),
    Group = case Type of
        regexp -> [$(, Part#part.value, $)];
        segment when Named -> [];
        segment -> [$(, segment_source(St), $)];
        wildcard when not Named, Grouped orelse Prefix =/= <<>> -> "*";
        wildcard when not Named ->
            case Previous of
                #part{type = Before, modifier = ""} when Before =/= text -> "(.*)";
                _ -> "*"
            end;
        wildcard -> "(.*)"
    end,
    %% or the suffix would be read as more of the name
    Escape = [$\\ || Type =:= segment, Named, Suffix =/= <<>>,
                     is_name_part(binary:first(Suffix))],
    Body = [escape_pattern(Prefix), [[$:, Part#part.name] || Named], Group, Escape,
            escape_pattern(Suffix)],
    [case Grouped of true -> [${, Body, $}]; false -> Body end, Part#part.modifier
     | pattern(Part, Rest, St)].

%% whether what comes after a name would be read as more of the group
runs_on(#part{type = segment, modifier = ""}, [#part{type = text, value = Value} | _]) ->
    Value =/= <<>> andalso is_name_part(binary:first(Value));
runs_on(#part{type = segment, modifier = ""},
        [#part{name = Name, prefix = <<>>, suffix = <<>>} | _]) ->
    ?IS_DIGIT(binary:first(Name));
runs_on(_, _) -> false.

%% whether the text before a group ends in what would be read as its prefix
takes_prefix(#part{type = text, value = Value}, #st{prefix = Prefix}) ->
    Value =/= <<>> andalso [binary:last(Value)] =:= Prefix;
takes_prefix(_, _) -> false.

escape_pattern(Text) -> escape(Text, "+*?:{}()\\").

escape(Text, Special) ->
    lists:flatmap(fun(C) ->
        case lists:member(C, Special) of
            true -> [$\\, C];
            false -> [C]
        end
    end, unicode:characters_to_list(Text)).

%% ---- what text becomes in a url

encode(_, []) -> <<>>;
encode(protocol, [C | Rest] = Value) ->
    IsPart = fun(P) -> ?IS_ALPHA(P) orelse ?IS_DIGIT(P) orelse lists:member(P, "+-.") end,
    (?IS_ALPHA(C) andalso lists:all(IsPart, Rest)) orelse throw(failure),
    list_to_binary(string:lowercase(Value));
encode(Name, Value) when Name =:= username; Name =:= password ->
    spark_url_ffi:encode_all(Value, userinfo);
encode(hostname, Value) -> spark_url_ffi:hostname(Value);
encode(port, Value) -> port(Value, <<>>);
%% not in the standard: "\\" stays as it is
encode(pathname, [$/ | _] = Value) -> spark_url_ffi:pathname(Value);
encode(pathname, Value) ->
    %% "-" so that a dot at the start doesn't count as a whole segment
    case spark_url_ffi:pathname("/-" ++ Value) of
        <<"/-", Pathname/binary>> -> Pathname;
        _ -> throw(failure)
    end;
%% not in the standard: "//host/path" is only "/path", and spaces at the end go
encode(opaque_pathname, Value) ->
    maps:get(pathname, spark_url_ffi:parts("x:" ++ Value, none));
encode(search, Value) ->
    spark_url_ffi:encode_all(spark_url_ffi:strip_tab_newline(Value), query);
encode(hash, Value) ->
    spark_url_ffi:encode_all(spark_url_ffi:strip_tab_newline(Value), fragment).

ipv6(Value) ->
    lists:all(fun(C) -> ?IS_HEX(C) orelse lists:member(C, "[]:") end, Value)
        orelse throw(failure),
    list_to_binary(string:lowercase(Value)).

%% like the url parser, only reads the digits in front
port(Value, Protocol) ->
    Chars = spark_url_ffi:strip_tab_newline(Value),
    case lists:splitwith(fun(C) -> ?IS_DIGIT(C) end, Chars) of
        {[], []} -> <<>>;
        {[], _} -> throw(failure);
        {Digits, _} ->
            Port = list_to_integer(Digits),
            Port > 65535 andalso throw(failure),
            case spark_url_ffi:default_port(Protocol) of
                Port -> <<>>;
                _ -> integer_to_binary(Port)
            end
    end.

%% ---- patterns and urls given by parts, maybe with a base url

%% not in the standard: without a base url, a path alone is a url too, whose
%% other parts are empty
read_url(Input, none) ->
    catching(fun() -> spark_url_ffi:parts(Input, empty) end);
read_url(Input, Base) ->
    catching(fun() -> spark_url_ffi:parts(Input, Base) end).

%% all the parts of a url from some of them
read_parts(Given) ->
    catching(fun() ->
        Parts = maps:merge(all(<<>>), resolve(Given, url)),
        Encode = fun(Name, Text, Protocol) ->
            case is_map_key(Name, Given) of
                true -> encode_in(Protocol, Name, unicode:characters_to_list(Text));
                false -> Text
            end
        end,
        Protocol = Encode(protocol, maps:get(protocol, Parts), <<>>),
        maps:map(fun(protocol, _) -> Protocol;
                    (Name, Text) -> Encode(Name, Text, Protocol)
                 end, Parts)
    end).

encode_in(Protocol, port, Value) -> port(Value, Protocol);
encode_in(Protocol, pathname, Value) ->
    case Protocol =:= <<>> orelse spark_url_ffi:special(Protocol) of
        true -> encode(pathname, Value);
        false -> encode(opaque_pathname, Value)
    end;
encode_in(_, Name, Value) -> encode(Name, Value).

%% all the parts of a pattern from some of them
fill(Given) ->
    catching(fun() ->
        #{protocol := Protocol, port := Port} = Parts =
            maps:merge(all(<<"*">>), resolve(Given, pattern)),
        Default = spark_url_ffi:default_port(Protocol),
        case is_integer(Default) andalso integer_to_binary(Default) of
            Port -> Parts#{port => <<>>};
            _ -> Parts
        end
    end).

all(Text) ->
    maps:from_keys([protocol, username, password, hostname, port, pathname, search, hash], Text).

%% the given parts without what separates them, and those of the base url that
%% come before all that are given
resolve(#{base_url := BaseUrl} = Given, Type) ->
    Base = case Type of
        url -> spark_url_ffi:parts(BaseUrl, none);
        pattern ->
            maps:map(fun(_, Text) -> list_to_binary(escape_pattern(Text)) end,
                     spark_url_ffi:parts(BaseUrl, none))
    end,
    First = fun(Names) ->
        lists:takewhile(fun(Name) -> not is_map_key(Name, Given) end, Names)
    end,
    Login = case Type of
        url -> First([protocol, hostname, port, username, password]);
        pattern -> []
    end,
    Inherited = maps:with(Login ++ First([protocol, hostname, port, pathname, search, hash]), Base),
    Own = resolve(maps:remove(base_url, Given), Type),
    maps:merge(Inherited, case Own of
        #{pathname := Pathname} ->
            Own#{pathname => resolve_path(Pathname, maps:get(pathname, Base), Type)};
        _ -> Own
    end);
resolve(Given, _) ->
    maps:map(fun strip/2, Given).

strip(protocol, Text) ->
    Size = byte_size(Text) - 1,
    case Text of
        <<Scheme:Size/binary, $:>> -> Scheme;
        _ -> Text
    end;
strip(search, <<$?, Text/binary>>) -> Text;
strip(hash, <<$#, Text/binary>>) -> Text;
strip(_, Text) -> Text.

%% an opaque path doesn't start with a "/", and nothing is relative to it
resolve_path(Pathname, <<$/, _/binary>> = Base, Type) ->
    case is_absolute(Pathname, Type) of
        true -> Pathname;
        false ->
            [Folder, _] = string:split(Base, "/", trailing),
            <<Folder/binary, $/, Pathname/binary>>
    end;
resolve_path(Pathname, _, _) -> Pathname.

is_absolute(<<$/, _/binary>>, _) -> true;
is_absolute(<<C, $/, _/binary>>, pattern) when C =:= ${; C =:= $\\ -> true;
is_absolute(_, _) -> false.
