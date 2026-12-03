-module(eTodoMistAuth_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("eTodo/include/eTodo.hrl").

todo_list_order_test() ->
    {ok, _} = application:ensure_all_started(crypto),
    Database = spawn(fun database_fixture/0),
    true = register(eTodoDB, Database),
    try
        {ok, Server} = eTodoMistAuth:start_link(),
        try
            Token = <<"test-token">>,
            Session = {<<"test-user">>, erlang:system_time(second) + 60,
                       <<"test-csrf">>},
            sys:replace_state(Server, fun(_) -> #{Token => Session} end),
            Expected = [<<"All tasks">>, <<"alpha">>, <<"Beta">>, <<"Zulu">>],
            lists:foreach(
              fun(List) ->
                  {ok, Data} = eTodoMistAuth:todo_data(Token, List, true),
                  Page = json:decode(Data),
                  ?assertEqual(Expected, maps:get(<<"lists">>, Page)),
                  ?assertEqual(List, maps:get(<<"selected_list">>, Page))
              end, [<<"All tasks">>, <<"Zulu">>]),
            ?assertEqual({error, <<"invalid_list">>},
                         eTodoMistAuth:todo_data(Token, <<"Missing">>, true)),
            %% "Open task" picks a list that has the task.
            ?assertEqual({ok, <<"Zulu">>},
                         eTodoMistAuth:task_list(Token, <<"77">>, <<"Zulu">>)),
            ?assertEqual({ok, <<"Beta">>},
                         eTodoMistAuth:task_list(Token, <<"77">>,
                                                 <<"All tasks">>)),
            ?assertEqual({ok, <<"All tasks">>},
                         eTodoMistAuth:task_list(Token, <<"78">>, <<"Zulu">>)),
            ?assertEqual({error, <<"invalid_session">>},
                         eTodoMistAuth:task_list(<<"bad">>, <<"77">>, <<>>)),
            ?assertEqual({error, invalid_csrf},
                         eTodoMistAuth:move_task(
                           Token, <<"wrong-csrf">>, <<"alpha">>,
                           <<"77">>, <<>>)),
            application:set_env(eTodo, user, "test-user"),
            try
                ?assertEqual({ok, nil},
                             eTodoMistAuth:move_task(
                               Token, <<"test-csrf">>, <<"alpha">>,
                               <<"77">>, <<>>)),
                ?assertEqual({error, invalid_csrf},
                             eTodoMistAuth:sort_tasks(
                               Token, <<"wrong-csrf">>, <<"Beta">>)),
                %% The fixture only accepts the expected alphabetical order.
                ?assertEqual({ok, nil},
                             eTodoMistAuth:sort_tasks(
                               Token, <<"test-csrf">>, <<"Beta">>))
            after
                application:unset_env(eTodo, user)
            end
        after
            gen_server:stop(Server)
        end
    after
        Monitor = monitor(process, Database),
        Database ! stop,
        receive
            {'DOWN', Monitor, process, Database, normal} -> ok
        after 1000 ->
            error(database_fixture_did_not_stop)
        end
    end.

database_fixture() ->
    receive
        {'$gen_call', From, {vault_call, _, Request}} ->
            self() ! {'$gen_call', From, Request},
            database_fixture();
        {'$gen_call', From, vaultLifetime} ->
            gen_server:reply(From, 0),
            database_fixture();
        {'$gen_call', From, {vaultLifetime, _}} ->
            gen_server:reply(From, 0),
            database_fixture();
        {'$gen_call', From, {vaultUnlocked, _, _}} ->
            gen_server:reply(From, true),
            database_fixture();
        {'$gen_call', From, {readUserCfg, "test-user"}} ->
            gen_server:reply(From, #userCfg{lists = ["Zulu", "All tasks",
                                                    "alpha", "Beta",
                                                    "All tasks"]}),
            database_fixture();
        {'$gen_call', From, {getETodos, "test-user", "alpha", [],
                             "", undefined}} ->
            gen_server:reply(From, [#etodo{uidDB = 77}]),
            database_fixture();
        {'$gen_call', From, {moveTo, "test-user", _Parent, 77, undefined}} ->
            gen_server:reply(From, {atomic, ok}),
            database_fixture();
        {'$gen_call', From, {getETodos, "test-user", "Beta", [],
                             "", undefined}} ->
            Titles = ["Örn", "apple", undefined, "Zebra", "Ål", "äpple",
                      <<"Banan">>],
            gen_server:reply(From, [#etodo{uidDB = Uid, description = Title}
                                    || {Uid, Title} <-
                                           lists:zip(lists:seq(1, 7), Titles)]),
            database_fixture();
        {'$gen_call', From, {setTodoOrder, "test-user", "Beta", Order}} ->
            gen_server:reply(From, case Order of
                                       [3, 2, 7, 4, 5, 6, 1] -> {atomic, ok};
                                       _ -> {aborted, {unexpected, Order}}
                                   end),
            database_fixture();
        {'$gen_call', From, {getETodos, "test-user", _List, _Filter,
                             _Search, _Cfg}} ->
            gen_server:reply(From, []),
            database_fixture();
        {'$gen_call', From, {getReminders, "test-user"}} ->
            gen_server:reply(From, []),
            database_fixture();
        {'$gen_call', From, {getLists, "test-user", 77}} ->
            gen_server:reply(From, ["All tasks", "Beta", "Zulu"]),
            database_fixture();
        {'$gen_call', From, {getLists, "test-user", _Uid}} ->
            gen_server:reply(From, ["All tasks"]),
            database_fixture();
        stop ->
            ok
    end.
