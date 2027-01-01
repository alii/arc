%% Writes dates and times for the browser playground with the page's own Intl.
%%
%% The real module (src/arc/rt/builtins/intl_date_time.gleam) uses glintl, whose
%% locale data is several times the size of everything else in arc.avm. The
%% browser has the same data, so a formatter here is the arguments of an
%% Intl.DateTimeFormat, and each call runs one on the page through
%% arc_js_bridge.
-module(arc@rt@builtins@intl_date_time).
-export([locale_defaults/1, formatter/1, to_text/2, to_parts/2, zone_name/4]).

-define(RS, 30).   %% between parts
-define(GS, 29).   %% between a part's type and its text

locale_defaults(Tag) when Tag =:= <<"en-US">>; Tag =:= <<"en">> ->
    {locale_defaults, <<"gregory">>, <<"latn">>, h12};
locale_defaults(Tag) ->
    Script = <<"(function () { var o = new Intl.DateTimeFormat(",
               (arc_js_bridge:js_string(Tag))/binary,
               ", { hour: 'numeric' }).resolvedOptions();",
               " return [o.calendar, o.numberingSystem, o.hourCycle].join('\\x1e'); })()">>,
    case arc_js_bridge:call(Script) of
        {ok, Reply} ->
            [Calendar, Numbers, Hours] = binary:split(Reply, <<?RS>>, [global]),
            {locale_defaults, Calendar, Numbers, hour_cycle(Hours)};
        {error, _Reason} ->
            locale_defaults(<<"en">>)
    end.

hour_cycle(<<"h11">>) -> h11;
hour_cycle(<<"h23">>) -> h23;
hour_cycle(<<"h24">>) -> h24;
hour_cycle(_) -> h12.

%% {the locale as JS source, the options as the inside of a JS object}
formatter({date_time_pattern, Locale, Calendar, Numbers, HourCycle, Shown}) ->
    {arc_js_bridge:js_string(Locale),
     iolist_to_binary([
         "calendar: ", arc_js_bridge:js_string(Calendar),
         ", numberingSystem: ", arc_js_bridge:js_string(Numbers),
         option("hourCycle", HourCycle),
         shown(Shown)
     ])}.

shown({shown_styles, Date, Time}) ->
    [option("dateStyle", Date), option("timeStyle", Time)];
shown({shown_components,
       {date_time_components, Weekday, Era, Year, Month, Day, DayPeriod, Hour,
        Minute, Second, FractionalDigits, ZoneName}}) ->
    [option("weekday", Weekday), option("era", Era), option("year", Year),
     option("month", Month), option("day", Day),
     option("dayPeriod", DayPeriod), option("hour", Hour),
     option("minute", Minute), option("second", Second),
     option("fractionalSecondDigits", FractionalDigits),
     option("timeZoneName", ZoneName)].

option(_Name, none) -> [];
option(Name, {some, Value}) -> [", ", Name, ": ", value(Value)].

value(N) when is_integer(N) -> integer_to_binary(N);
value({month_num, Width}) -> value(Width);
value({month_name, Width}) -> value(Width);
value(H) when H =:= h11; H =:= h12; H =:= h23; H =:= h24 ->
    ["'", atom_to_binary(H, utf8), "'"];
value(date_full) -> "'full'";
value(date_long) -> "'long'";
value(date_medium) -> "'medium'";
value(date_short) -> "'short'";
value(time_full) -> "'full'";
value(time_long) -> "'long'";
value(time_medium) -> "'medium'";
value(time_short) -> "'short'";
value(numeric) -> "'numeric'";
value(two_digit) -> "'2-digit'";
value(width_narrow) -> "'narrow'";
value(width_short) -> "'short'";
value(width_long) -> "'long'";
value(zone_short) -> "'short'";
value(zone_long) -> "'long'";
value(zone_short_offset) -> "'shortOffset'";
value(zone_long_offset) -> "'longOffset'";
value(zone_short_generic) -> "'shortGeneric'";
value(zone_long_generic) -> "'longGeneric'".

to_text(Formatter, ClockMs) ->
    text([], parts(Formatter, ClockMs, <<"UTC">>)).

text(Acc, []) -> iolist_to_binary(lists:reverse(Acc));
text(Acc, [{part, _, Text} | Rest]) -> text([Text | Acc], Rest).

to_parts(Formatter, ClockMs) ->
    parts(Formatter, ClockMs, <<"UTC">>).

zone_name(Formatter, InstantMs, {some, Id}, OffsetSeconds) ->
    case zone_part(parts(Formatter, InstantMs, Id)) of
        %% a zone the browser doesn't know
        <<>> -> zone_name(Formatter, InstantMs, none, OffsetSeconds);
        Name -> Name
    end;
zone_name(Formatter, InstantMs, none, OffsetSeconds) ->
    zone_part(parts(Formatter, InstantMs, offset_id(OffsetSeconds div 60))).

zone_part([]) -> <<>>;
zone_part([{part, part_time_zone_name, Text} | _]) -> Text;
zone_part([_ | Rest]) -> zone_part(Rest).

offset_id(Minutes) when Minutes < 0 -> offset_id(<<"-">>, -Minutes);
offset_id(Minutes) -> offset_id(<<"+">>, Minutes).

offset_id(Sign, Minutes) ->
    <<Sign/binary, (pad2(Minutes div 60))/binary, ":",
      (pad2(Minutes rem 60))/binary>>.

pad2(N) when N < 10 -> <<"0", (integer_to_binary(N))/binary>>;
pad2(N) -> integer_to_binary(N).

%% newer browsers put a narrow space before AM and PM, glintl a plain one
parts({Locale, Options}, Ms, Zone) ->
    Script = <<"new Intl.DateTimeFormat(", Locale/binary, ", { ",
               Options/binary, ", timeZone: ",
               (arc_js_bridge:js_string(Zone))/binary, " }).formatToParts(",
               (integer_to_binary(Ms))/binary,
               ").map(function (p) { return p.type + '\\x1d' + p.value; })",
               ".join('\\x1e').replace(/[\\u202f\\u2009]/g, ' ')">>,
    case arc_js_bridge:call(Script) of
        {ok, Reply} ->
            [part(P) || P <- binary:split(Reply, <<?RS>>, [global])];
        {error, _Reason} ->
            []
    end.

part(TypeAndText) ->
    [Type, Text] = binary:split(TypeAndText, <<?GS>>),
    {part, part_type(Type), Text}.

part_type(<<"era">>) -> part_era;
part_type(<<"year">>) -> part_year;
part_type(<<"relatedYear">>) -> part_related_year;
part_type(<<"yearName">>) -> part_year_name;
part_type(<<"month">>) -> part_month;
part_type(<<"day">>) -> part_day;
part_type(<<"weekday">>) -> part_weekday;
part_type(<<"dayPeriod">>) -> part_day_period;
part_type(<<"hour">>) -> part_hour;
part_type(<<"minute">>) -> part_minute;
part_type(<<"second">>) -> part_second;
part_type(<<"fractionalSecond">>) -> part_fractional_second;
part_type(<<"timeZoneName">>) -> part_time_zone_name;
part_type(<<"literal">>) -> part_literal;
part_type(_) -> part_unknown.
