-module(etodo_test_browser).

%% Adapted from rmCMG/tests/rmcmg_test_browser.erl; see rmcmg-browser-LICENSE.

-export([start/1, stop/1, navigate/2, execute_script/2, screenshot/2,
         set_window_size/3]).

-define(TIMEOUT_MS, 30000).

start(PrivDir) ->
    case os:getenv("ETODO_TEST_BROWSER") of
        false -> start_backend(firefox, PrivDir);
        "firefox" -> start_backend(firefox, PrivDir);
        "chrome" -> start_backend(chrome, PrivDir);
        Other -> {error, {invalid_browser, Other}}
    end.

start_backend(firefox, PrivDir) ->
    case os:find_executable("firefox") of
        false -> {skip, "Firefox selected but firefox is not installed"};
        Firefox -> start_browser(Firefox, filename:join(PrivDir, "firefox-profile"))
    end;
start_backend(chrome, PrivDir) ->
    case find_chrome() of
        false -> {skip, "Chrome selected but no Chrome/Chromium executable is installed"};
        Chrome -> start_chrome(Chrome, filename:join(PrivDir, "chrome-profile"))
    end.

find_chrome() ->
    find_executable(["google-chrome", "google-chrome-stable", "chromium",
                     "chromium-browser"]).

find_executable([]) -> false;
find_executable([Name | Rest]) ->
    case os:find_executable(Name) of
        false -> find_executable(Rest);
        Executable -> Executable
    end.

stop({_Backend, Browser, Profile, OsPid}) ->
    try stop_browser(Browser, OsPid)
    after _ = file:del_dir_r(Profile)
    end,
    ok.

navigate({Backend, Browser, _Profile, _OsPid}, Url) ->
    request(Backend, Browser, {navigate, Url}).

execute_script({Backend, Browser, _Profile, _OsPid}, Script) ->
    case request(Backend, Browser, {execute_script, Script}) of
        {ok, #{<<"value">> := Value}} -> {ok, Value};
        {ok, #{<<"result">> := #{<<"value">> := Value}}} -> {ok, Value};
        {ok, #{<<"result">> := _Undefined}} -> {ok, null};
        {ok, Value} when Backend =:= firefox -> {ok, Value};
        {ok, #{<<"exceptionDetails">> := Error}} -> {error, {javascript_exception, Error}};
        Error -> Error
    end.

set_window_size({Backend, Browser, _Profile, _OsPid}, Width, Height) ->
    case request(Backend, Browser, {set_window_size, Width, Height}) of
        {ok, _} -> ok;
        Error -> Error
    end.

screenshot({Backend, Browser, _Profile, _OsPid}, Path) ->
    case request(Backend, Browser, screenshot) of
        {ok, #{<<"value">> := Data}} -> file:write_file(Path, base64:decode(Data));
        {ok, #{<<"data">> := Data}} -> file:write_file(Path, base64:decode(Data));
        {ok, Data} when is_binary(Data) -> file:write_file(Path, base64:decode(Data));
        Error -> Error
    end.

request(Backend, Browser, Operation) ->
    Ref = monitor(process, Browser),
    Browser ! {call, self(), Ref, Operation},
    receive
        {Ref, {ok, Result}} -> demonitor(Ref, [flush]), {ok, Result};
        {Ref, {error, Error}} -> demonitor(Ref, [flush]), {error, {Backend, Error}};
        {'DOWN', Ref, process, _, Reason} -> {error, {browser_down, Reason}}
    after 2 * ?TIMEOUT_MS ->
        {error, {browser_timeout, Operation}}
    end.

%%% Browser owner process
%% CT runs group setup in a short-lived process, so a separate process owns
%% the Firefox port and Marionette socket for the whole group.

start_browser(Firefox, Profile) ->
    ok = file:make_dir(Profile),
    ok = file:write_file(filename:join(Profile, "user.js"), firefox_prefs()),
    Parent = self(),
    Pid = spawn(fun() -> browser_init(Parent, Firefox, Profile) end),
    receive
        {Pid, {ready, OsPid}} -> {ok, {firefox, Pid, Profile, OsPid}};
        {Pid, {error, Reason}} ->
            ok = file:del_dir_r(Profile),
            {error, {firefox_start, Reason}}
    after 2 * ?TIMEOUT_MS ->
        exit(Pid, kill),
        ok = file:del_dir_r(Profile),
        {error, firefox_start_timeout}
    end.

start_chrome(Chrome, Profile) ->
    ok = file:make_dir(Profile),
    Parent = self(),
    Pid = spawn(fun() -> chrome_init(Parent, Chrome, Profile) end),
    receive
        {Pid, {ready, OsPid}} -> {ok, {chrome, Pid, Profile, OsPid}};
        {Pid, {error, Reason}} ->
            chrome_start_error(Reason, Profile)
    after 2 * ?TIMEOUT_MS ->
        exit(Pid, kill),
        chrome_start_error(chrome_start_timeout, Profile)
    end.

chrome_start_error(Reason, Profile) ->
    case delete_profile(Profile) of
        ok -> {error, {chrome_start, Reason}};
        {error, CleanupReason} ->
            {error, {chrome_start, Reason, {profile_cleanup, CleanupReason}}}
    end.

delete_profile(Profile) ->
    try file:del_dir_r(Profile)
    catch Class:Reason -> {error, {Class, Reason}}
    end.

stop_browser(Browser, OsPid) ->
    Ref = monitor(process, Browser),
    Browser ! {stop, self(), Ref},
    receive
        {Ref, ok} ->
            receive {'DOWN', Ref, process, Browser, _} -> ok
            after 5000 -> exit(Browser, kill), kill_browser(OsPid)
            end;
        {'DOWN', Ref, process, _, _} -> ok
    after 2 * ?TIMEOUT_MS ->
        exit(Browser, kill), kill_browser(OsPid)
    end.

browser_init(Parent, Firefox, Profile) ->
    Port = open_port({spawn_executable, Firefox},
                     [{args, ["--headless", "--no-remote", "--profile", Profile,
                              "--marionette", "about:blank"]},
                      exit_status, stderr_to_stdout, binary]),
    {os_pid, OsPid} = erlang:port_info(Port, os_pid),
    State = #{port => Port, os_pid => OsPid, seq => 1},
    try start_session(State, Profile) of
        Session ->
            Parent ! {self(), {ready, OsPid}},
            browser_loop(Session, Profile)
    catch
        Class:Reason ->
            kill_browser(OsPid),
            Parent ! {self(), {error, {Class, Reason}}}
    after
        cleanup_process(Port, OsPid)
    end.

cleanup_chrome_start(Port, OsPid) ->
    try
        kill_browser(OsPid),
        cleanup_process(Port, OsPid),
        ok
    catch Class:Reason:Stacktrace ->
        {error, {Class, Reason, Stacktrace}}
    end.

chrome_init(Parent, Chrome, Profile) ->
    Port = open_port({spawn_executable, Chrome},
        [{args, ["--headless=new", "--no-first-run", "--no-default-browser-check",
                 "--disable-background-networking", "--disable-extensions",
                 "--disable-sync", "--metrics-recording-only",
                 "--remote-debugging-address=127.0.0.1", "--remote-debugging-port=0",
                 "--remote-allow-origins=http://127.0.0.1",
                 "--user-data-dir=" ++ Profile,
                 "--proxy-server=http://127.0.0.1:9", "about:blank"]},
         exit_status, stderr_to_stdout, binary]),
    {os_pid, OsPid} = erlang:port_info(Port, os_pid),
    try start_chrome_session(Port, Profile) of
        State ->
            Parent ! {self(), {ready, OsPid}},
            chrome_loop(State, Profile)
    catch
        Class:Reason:Stacktrace ->
            Cleanup = cleanup_chrome_start(Port, OsPid),
            Parent ! {self(), {error, {Class, Reason, Stacktrace, Cleanup}}}
    after
        try cleanup_process(Port, OsPid)
        catch _:_ -> ok
        end
    end.

start_chrome_session(Port, Profile) ->
    DebugPort = wait_for_chrome(Port, Profile,
        erlang:monotonic_time(millisecond) + ?TIMEOUT_MS),
    {ok, WebSocketPath} = chrome_websocket(DebugPort),
    {ok, Cdp} = etodo_test_cdp:connect(DebugPort, WebSocketPath),
    State0 = #{port => Port, os_pid => element(2, erlang:port_info(Port, os_pid)),
               cdp => Cdp},
    {{ok, _}, State1} = chrome_command(State0, <<"Page.enable">>, #{}),
    {{ok, _}, State2} = chrome_command(State1, <<"Runtime.enable">>, #{}),
    State2.

wait_for_chrome(Port, Profile, Deadline) ->
    receive
        {Port, {exit_status, Status}} -> error({chrome_exited, Status})
    after 0 -> ok
    end,
    case chrome_debug_port(Profile) of
        {ok, DebugPort} ->
            case chrome_websocket(DebugPort) of
                {ok, _Path} -> DebugPort;
                _ -> retry_chrome(Port, Profile, Deadline)
            end;
        _ -> retry_chrome(Port, Profile, Deadline)
    end.

retry_chrome(Port, Profile, Deadline) ->
    erlang:monotonic_time(millisecond) < Deadline orelse error(chrome_devtools_not_ready),
    timer:sleep(100),
    wait_for_chrome(Port, Profile, Deadline).

chrome_debug_port(Profile) ->
    case file:read_file(filename:join(Profile, "DevToolsActivePort")) of
        {ok, Contents} ->
            [PortText | _] = string:split(string:trim(Contents), "\n", all),
            case string:to_integer(PortText) of
                {Port, _} when Port > 0 -> {ok, Port};
                _ -> error
            end;
        _ -> error
    end.

chrome_websocket(Port) ->
    _ = application:ensure_all_started(inets),
    Url = "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/json/list",
    case httpc:request(get, {Url, []}, [{timeout, 2000}], [{body_format, binary}]) of
        {ok, {{_, 200, _}, _Headers, Body}} ->
            case json:decode(Body) of
                [#{<<"type">> := <<"page">>,
                   <<"webSocketDebuggerUrl">> := WsUrl} | _] ->
                    chrome_websocket_path(WsUrl, Port);
                _ -> error
            end;
        _ -> error
    end.

chrome_websocket_path(WsUrl, Port) ->
    try uri_string:parse(WsUrl) of
                #{scheme := <<"ws">>, host := <<"127.0.0.1">>, port := Port,
                    path := Path} ->
            {ok, unicode:characters_to_binary(Path)};
        _ -> error
    catch _:_ -> error
    end.

start_session(State = #{port := Port}, Profile) ->
    Deadline = erlang:monotonic_time(millisecond) + ?TIMEOUT_MS,
    MarionettePort = wait_for_marionette(Port, Profile, Deadline),
    {ok, Socket} = gen_tcp:connect({127, 0, 0, 1}, MarionettePort,
                                   [binary, {packet, raw}, {active, false}], ?TIMEOUT_MS),
    _Greeting = receive_packet(Socket),
    Session = State#{socket => Socket},
    {{ok, _Capabilities}, Next} = marionette(Session, <<"WebDriver:NewSession">>,
        #{capabilities => #{alwaysMatch => #{acceptInsecureCerts => false}}}),
    Next.

wait_for_marionette(Port, Profile, Deadline) ->
    receive
        {Port, {exit_status, Status}} -> error({firefox_exited, Status})
    after 0 -> ok
    end,
    case marionette_port(Profile) of
        {Number, <<>>} when is_integer(Number), Number > 0 ->
            Number;
        _ ->
            erlang:monotonic_time(millisecond) < Deadline orelse error(marionette_not_ready),
            timer:sleep(100),
            wait_for_marionette(Port, Profile, Deadline)
    end.

marionette_port(Profile) ->
    case file:read_file(filename:join(Profile, "MarionetteActivePort")) of
        {ok, Text} -> string:to_integer(string:trim(Text));
        Error -> Error
    end.

browser_loop(State = #{port := Port}, Profile) ->
    receive
        {call, From, Ref, screenshot} ->
            {Reply, Next} = marionette(State, <<"WebDriver:TakeScreenshot">>,
                                      #{id => null, full => true, highlights => []}),
            From ! {Ref, Reply},
            browser_loop(Next, Profile);
        {call, From, Ref, {navigate, Url}} ->
            {Reply, Next} = marionette(State, <<"WebDriver:Navigate">>, #{url => Url}),
            From ! {Ref, Reply},
            browser_loop(Next, Profile);
        {call, From, Ref, {set_window_size, Width, Height}} ->
            {Reply, Next} = marionette(State, <<"WebDriver:SetWindowRect">>,
                                      #{width => Width, height => Height}),
            From ! {Ref, Reply},
            browser_loop(Next, Profile);
        {call, From, Ref, {execute_script, Script}} ->
            Params = #{script => Script, args => [], newSandbox => true,
                       sandbox => <<"default">>, line => 1, filename => <<"ct">>},
            {Reply, Next} = marionette(State, <<"WebDriver:ExecuteScript">>, Params),
            From ! {Ref, Reply},
            browser_loop(Next, Profile);
        {stop, From, Ref} ->
            quit_firefox(State),
            From ! {Ref, ok};
        {Port, {data, _Output}} ->
            browser_loop(State, Profile);
        {Port, {exit_status, Status}} ->
            exit({firefox_exited, Status})
    end.

chrome_loop(State = #{port := Port}, Profile) ->
    receive
        {call, From, Ref, screenshot} ->
            {Reply, Next} = chrome_command(State, <<"Page.captureScreenshot">>,
                                          #{captureBeyondViewport => true}),
            From ! {Ref, Reply},
            chrome_loop(Next, Profile);
        {call, From, Ref, {navigate, Url}} ->
            {CommandReply, Next} = chrome_command(State, <<"Page.navigate">>,
                                                   #{url => Url}),
            Reply = case CommandReply of
                {ok, #{<<"errorText">> := Error}} -> {error, {navigation, Error}};
                Other -> Other
            end,
            From ! {Ref, Reply},
            chrome_loop(Next, Profile);
        {call, From, Ref, {set_window_size, Width, Height}} ->
            {Reply, Next} = chrome_command(
                              State, <<"Emulation.setDeviceMetricsOverride">>,
                              #{width => Width, height => Height,
                                deviceScaleFactor => 1, mobile => false}),
            From ! {Ref, Reply},
            chrome_loop(Next, Profile);
        {call, From, Ref, {execute_script, Script}} ->
            Expression = <<"(function(){\n", Script/binary, "\n}).call(null)">>,
            Params = #{expression => Expression, returnByValue => true,
                       awaitPromise => true, userGesture => true},
            {Reply, Next} = chrome_command(State, <<"Runtime.evaluate">>, Params),
            From ! {Ref, Reply},
            chrome_loop(Next, Profile);
        {stop, From, Ref} ->
            _ = chrome_command(State, <<"Browser.close">>, #{}),
            etodo_test_cdp:close(maps:get(cdp, State)),
            From ! {Ref, ok};
        {Port, {data, _Output}} -> chrome_loop(State, Profile);
        {Port, {exit_status, Status}} -> exit({chrome_exited, Status})
    end.

chrome_command(State = #{cdp := Cdp}, Method, Params) ->
    case etodo_test_cdp:command(Cdp, Method, Params) of
        {{ok, Result}, NextCdp} -> {{ok, Result}, State#{cdp := NextCdp}};
        {{error, Error}, NextCdp} -> {{error, Error}, State#{cdp := NextCdp}}
    end.

quit_firefox(State = #{socket := Socket, port := Port, os_pid := OsPid}) ->
    try marionette(State, <<"Marionette:Quit">>, #{flags => [<<"eForceQuit">>]})
    catch _:_ -> ok
    end,
    gen_tcp:close(Socket),
    wait_for_exit(Port, OsPid).

wait_for_exit(Port, OsPid) ->
    try erlang:port_close(Port)
    catch _:_ -> ok
    end,
    receive
        {Port, {exit_status, _}} -> ok;
        {Port, {data, _}} -> wait_for_exit(Port, OsPid)
    after 10000 ->
        kill_browser(OsPid)
    end.

cleanup_process(Port, OsPid) ->
    case erlang:port_info(Port) of
        undefined -> ok;
        _ -> wait_for_exit(Port, OsPid)
    end.

kill_browser(OsPid) ->
    os:cmd("kill -KILL " ++ integer_to_list(OsPid)),
    ok.

%%% Marionette protocol: "<length>:<json>" packets.

marionette(State = #{socket := Socket, seq := Seq}, Name, Params) ->
    Data = iolist_to_binary(json:encode([0, Seq, Name, Params])),
    ok = gen_tcp:send(Socket, [integer_to_binary(byte_size(Data)), $:, Data]),
    [1, Seq, Error, Result] = receive_packet(Socket),
    {marionette_result(Error, Result), State#{seq := Seq + 1}}.

marionette_result(null, Result) -> {ok, Result};
marionette_result(Error, _Result) -> {error, Error}.

receive_packet(Socket) ->
    Length = receive_length(Socket, <<>>),
    {ok, Data} = gen_tcp:recv(Socket, Length, ?TIMEOUT_MS),
    json:decode(Data).

receive_length(Socket, Digits) ->
    case gen_tcp:recv(Socket, 1, ?TIMEOUT_MS) of
        {ok, <<$:>>} -> binary_to_integer(Digits);
        {ok, Digit} -> receive_length(Socket, <<Digits/binary, Digit/binary>>)
    end.

firefox_prefs() ->
    Prefs = [{<<"marionette.port">>, 0},
             {<<"marionette.host">>, <<"127.0.0.1">>},
             {<<"browser.shell.checkDefaultBrowser">>, false},
             {<<"browser.startup.homepage_override.mstone">>, <<"ignore">>},
             {<<"browser.startup.page">>, 0},
             {<<"app.update.auto">>, false},
             {<<"datareporting.healthreport.uploadEnabled">>, false},
             {<<"datareporting.policy.dataSubmissionEnabled">>, false},
             {<<"toolkit.telemetry.enabled">>, false},
             %% External requests go to a closed proxy; only loopback is exempt.
             {<<"network.proxy.type">>, 1},
             {<<"network.proxy.http">>, <<"127.0.0.1">>},
             {<<"network.proxy.http_port">>, 9},
             {<<"network.proxy.ssl">>, <<"127.0.0.1">>},
             {<<"network.proxy.ssl_port">>, 9},
             {<<"network.proxy.no_proxies_on">>, <<"127.0.0.1,localhost">>}],
    [["user_pref(", json:encode(Key), ", ", json:encode(Value), ");\n"]
     || {Key, Value} <- Prefs].