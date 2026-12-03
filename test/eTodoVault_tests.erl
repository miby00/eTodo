-module(eTodoVault_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("eTodo/include/eTodo.hrl").
-include_lib("wx/include/wx.hrl").

vault_test_() ->
    {setup, fun setup/0, fun cleanup/1,
     fun(Dir) -> {timeout, 60, fun() -> protected_workflow(Dir) end} end}.

setup() ->
    application:stop(mnesia),
    Dir = filename:join("/tmp", "etodo-vault-" ++
                          integer_to_list(erlang:unique_integer([positive]))),
    application:set_env(mnesia, dir, Dir),
    application:set_env(eTodo, mode, "noGui"),
    ok = filelib:ensure_dir(filename:join(Dir, "schema.DAT")),
    ok = mnesia:create_schema([node()]),
    {ok, _} = application:ensure_all_started(mnesia),
    {ok, Pid} = eTodoDB:start_link(),
    unlink(Pid),
    {atomic, ok} = mnesia:transaction(fun() ->
        mnesia:write(#userCfg{userName = "u", lists = ["Private", "Work"]}),
        mnesia:write(#todo{uid = 1, owner = "u", description = "private title",
                          comment = "private notes", sharedWith = ["u"]}),
        mnesia:write(#todo{uid = 2, owner = "u", description = "ordinary"}),
        mnesia:write(#todo{uid = 3, owner = "u", description = "child"}),
        mnesia:write(#userInfo{userName = "u", uid = 1, parent = "Private", row = 0}),
        mnesia:write(#userInfo{userName = "u", uid = 1, parent = ?defTaskList, row = 0}),
        mnesia:write(#userInfo{userName = "u", uid = 2, parent = "Work", row = 0}),
        mnesia:write(#userInfo{userName = "u", uid = 2, parent = ?defTaskList, row = 1}),
        mnesia:write(#userInfo{userName = "u", uid = 3, parent = 1, row = 0}),
        mnesia:write(#workDesc{uid = "1", shortDesc = "sensitive work"}),
        mnesia:write(#logTime{uid = "1", timeEstimate = 20}),
        mnesia:write(#logWork{userName = "u", uid = 1, date = {2026, 12, 1},
                            hours = 2, minutes = 15}),
        ok
    end),
    Dir.

cleanup(Dir) ->
    gen_server:stop(eTodoDB),
    application:stop(mnesia),
    mnesia:delete_schema([node()]),
    file:del_dir_r(Dir),
    application:unset_env(mnesia, dir),
    application:unset_env(eTodo, mode).

protected_workflow(Dir) ->
    ?assertMatch(#todo{description = "ordinary"}, eTodoDB:getTodo(2)),
    BeforeProtection = filename:join(Dir, "before-protection.bup"),
    ok = mnesia:backup(BeforeProtection),
    Legacy = filename:join(Dir, "legacy.bup"),
    {ok, ok} = mnesia:traverse_backup(BeforeProtection, Legacy, fun
        ({schema, T, _} = Row, ok) ->
            case lists:member(T, [vault, vaultTask, vaultData, taskSecret]) of
                true -> {[], ok};
                false -> {[Row], ok}
            end;
        (Row, ok) -> {[Row], ok}
    end, ok),
    ?assertEqual(ok, eTodoDB:restoreBackup(Legacy)),
    ?assertEqual(ok, eTodoDB:protectList("u", "Private", <<"correct password">>)),
    Lifetime = eTodoDB:vaultLifetime("u", "Private"),
    ?assert(Lifetime > 590 andalso Lifetime =< 600),
    ?assertEqual(true, eTodoDB:isProtected(1)),
    ?assertEqual(true, eTodoDB:isProtected(3)),
    ?assertMatch(#todo{description = "private title"}, eTodoDB:getTodo(1)),
    ?assertEqual({ok, <<>>}, eTodoDB:getSecret(1)),
    ?assertEqual(ok, eTodoDB:saveSecret(1, <<"actual secret">>)),
    ?assertEqual({ok, <<"actual secret">>}, eTodoDB:getSecret(1)),
    ?assertEqual({error, remove_secrets_before_unprotecting},
                 eTodoDB:unprotectList("u", "Private")),
    {atomic, []} = mnesia:transaction(fun() -> mnesia:read(todo, 1) end),
    {atomic, []} = mnesia:transaction(fun() -> mnesia:read(workDesc, "1") end),
    {atomic, []} = mnesia:transaction(fun() -> mnesia:read(taskSecret, 1) end),
    {atomic, Rows} = mnesia:transaction(fun() ->
        mnesia:match_object(#vaultData{_ = '_'})
    end),
    Encoded = term_to_binary(Rows),
    ?assertEqual(nomatch, binary:match(Encoded, <<"actual secret">>)),
    ?assertEqual(nomatch, binary:match(Encoded, <<"private title">>)),
    ?assertEqual(nomatch, binary:match(Encoded, <<"sensitive work">>)),
    Backup = filename:join(Dir, "protected.bup"),
    ok = mnesia:backup(Backup),
    {ok, BackupBytes} = file:read_file(Backup),
    ?assertEqual(nomatch, binary:match(BackupBytes, <<"actual secret">>)),
    ?assertEqual(nomatch, binary:match(BackupBytes, <<"private title">>)),
    ?assertEqual(nomatch, binary:match(BackupBytes, <<"correct password">>)),
    check_restore(Dir, Legacy, BeforeProtection, Backup),
    ?assertEqual([], [T || T = #todo{uid = 1} <- eTodoDB:getAllTodos()]),
    ?assertEqual([], eTodoDB:getTodosSharedWith("u", "u")),
    OtherSession = fun(Fun) -> eTodoVault:with_context({web, <<"other">>}, Fun) end,
    ?assertEqual(undefined, OtherSession(fun() -> eTodoDB:getTodo(1) end)),
    ?assertEqual([], OtherSession(fun() ->
        eTodoDB:getETodos("u", "Private", [], "", undefined)
    end)),
    ?assertEqual(2, length([I || I = #userInfo{uid = 1} <-
                                  eTodoDB:getAllUserInfos()])),
    Todo = eTodoDB:getTodo(1),
    ?assertThrow({vault_error, protected_task_cannot_be_shared},
                 eTodoDB:updateTodoNoLocks(Todo#todo{sharedWith = ["u", "peer"]})),
    ?assertEqual(ok, eTodoDB:lockVaults()),
    ?assertEqual(undefined, eTodoDB:getTodo(1)),
    ?assertEqual({error, vault_locked}, eTodoDB:getSecret(1)),
    ?assertMatch(#todo{description = "ordinary"}, eTodoDB:getTodo(2)),
    ?assertEqual({error, incorrect_password},
                 eTodoDB:unlockList("u", "Private", <<"wrong">>)),
    ?assertEqual(ok, eTodoDB:unlockList("u", "Private", <<"correct password">>)),
    ?assertEqual({ok, <<"actual secret">>}, eTodoDB:getSecret(1)),
    VaultKey = {{"u", "Private"}, todo, 1},
    [Original] = mnesia:dirty_read(vaultData, VaultKey),
    {1, N, C, <<Byte, Rest/binary>>} = Original#vaultData.payload,
    mnesia:dirty_write(Original#vaultData{
                       payload = {1, N, C, <<(Byte bxor 1), Rest/binary>>}}),
    try
        ?assertThrow({vault_error, {vault_corrupt, authentication_failed}},
                     eTodoDB:getTodo(1))
    after mnesia:dirty_write(Original)
    end,
    sys:replace_state(eTodoDB, fun(S) ->
        Expired = maps:map(fun(_, {K, _}) ->
                         {K, erlang:monotonic_time(second) - 1}
                       end, element(5, S)),
        setelement(5, S, Expired)
    end),
    ?assertEqual(undefined, eTodoDB:getTodo(1)),
    ?assertEqual(ok, eTodoDB:unlockList("u", "Private", <<"correct password">>)),
    ok = gen_server:stop(eTodoDB),
    {ok, Restarted} = eTodoDB:start_link(),
    unlink(Restarted),
    ?assertEqual(undefined, eTodoDB:getTodo(1)),
    ?assertEqual(ok, eTodoDB:unlockList("u", "Private", <<"correct password">>)),
    ?assertEqual({ok, <<"actual secret">>}, eTodoDB:getSecret(1)),
    ?assertMatch(#todo{}, eTodoDB:getTodo(3)),
    _ = eTodoDB:updateTodoNoLocks(Todo#todo{comment = "updated notes"}),
    ?assertMatch(#todo{comment = "updated notes"}, eTodoDB:getTodo(1)),
    Ordinary = eTodoDB:getTodo(2),
    _ = eTodoDB:updateTodoNoLocks(Ordinary#todo{comment = "ordinary edit"}),
    ?assertEqual({true, false}, eTodoDB:undoStatus()),
    _ = eTodoDB:undo(),
    ?assertEqual(Ordinary, eTodoDB:getTodo(2)),
    ?assertEqual(ok, eTodoDB:saveSecret(1, <<>>)),
    ?assertEqual(ok, eTodoDB:unprotectList("u", "Private")),
    ?assertEqual(false, eTodoDB:isProtected(1)),
    ?assertEqual({ok, <<>>}, eTodoDB:getSecret(1)),
    ?assertEqual({error, secret_requires_protected_task},
                 eTodoDB:saveSecret(2, <<"not allowed">>)),
    check_failed_conversion(),
    web_workflow(Dir),
    case os:getenv("ETODO_GUI_TESTS") of
        "1" -> gui_workflow();
        _ -> ok
    end.

check_restore(Dir, Legacy, BeforeProtection, Protected) ->
    Ordinary = eTodoDB:getTodo(2),
    Changed = Ordinary#todo{comment = "after backup"},
    _ = eTodoDB:updateTodoNoLocks(Changed),
    [?assertEqual({error, unsafe_vault}, eTodoDB:restoreBackup(Path))
     || Path <- [Legacy, BeforeProtection]],
    ?assertEqual(Changed, eTodoDB:getTodo(2)),
    ?assertEqual({ok, <<"actual secret">>}, eTodoDB:getSecret(1)),
    Mixed = filename:join(Dir, "mixed.bup"),
    {ok, ok} = mnesia:traverse_backup(Protected, Mixed, fun
        (Row = #todo{uid = 2}, ok) -> {[Row, Row#todo{uid = 1}], ok};
        (Row, ok) -> {[Row], ok}
    end, ok),
    ?assertEqual({error, unsafe_vault}, eTodoDB:restoreBackup(Mixed)),
    ?assertEqual(Changed, eTodoDB:getTodo(2)),
    ?assertEqual([], mnesia:dirty_read(todo, 1)),
    ?assertEqual(ok, eTodoDB:restoreBackup(Protected)),
    ?assertEqual(Ordinary, eTodoDB:getTodo(2)),
    ?assertEqual(undefined, eTodoDB:getTodo(1)),
    ?assertEqual({false, false}, eTodoDB:undoStatus()),
    ok = eTodoDB:unlockList("u", "Private", <<"correct password">>),
    ?assertEqual({ok, <<"actual secret">>}, eTodoDB:getSecret(1)).

check_failed_conversion() ->
    Cfg = eTodoDB:readUserCfg("u"),
    eTodoDB:saveUserCfg(Cfg#userCfg{lists = ["Private", "Work", "Shared", "Files", "Frukt & grönt"]}),
    {atomic, ok} = mnesia:transaction(fun() ->
        mnesia:write(#todo{uid = 4, owner = "u", description = "shared",
                          sharedWith = ["u", "peer"]}),
        mnesia:write(#userInfo{userName = "u", uid = 4, parent = "Shared"}),
        mnesia:write(#userInfo{userName = "u", uid = 4, parent = ?defTaskList, row = 2}),
        mnesia:write(#todo{uid = 5, owner = "u", description = "![file](linkedFiles/image)"}),
        mnesia:write(#userInfo{userName = "u", uid = 5, parent = "Files"}),
        ok
    end),
    ?assertEqual({error, protected_task_cannot_be_shared},
                 eTodoDB:protectList("u", "Shared", <<"password">>)),
    ?assertEqual(unprotected, eTodoDB:vaultInfo("u", "Shared")),
    ?assertEqual(false, eTodoDB:isProtected(4)),
    ?assertMatch(#todo{description = "shared"}, eTodoDB:getTodo(4)),
    ?assertEqual({error, linked_content},
                 eTodoDB:protectList("u", "Files", <<"password">>)),
    ?assertEqual(false, eTodoDB:isProtected(5)).

web_workflow(Dir) ->
    ok = code:add_paths(filelib:wildcard("web/backend/build/dev/erlang/*/ebin")),
    {ok, _} = application:ensure_all_started(ssl),
    {ok, _} = application:ensure_all_started(etodo_web),
    {ok, _} = application:ensure_all_started(inets),
    {ok, _} = inets:start(httpc, [{profile, etodo_vault_test}]),
    application:set_env(eTodo, user, "u"),
    {ok, Auth} = eTodoMistAuth:start_link(),
    {ok, Token} = eTodoMistAuth:external_login(<<"u">>),
    {ok, OtherToken} = eTodoMistAuth:external_login(<<"u">>),
    {ok, Settings} = eTodoMistAuth:settings_data(Token),
    Csrf = maps:get(<<"csrf">>, json:decode(Settings)),
    ok = eTodoCerts:ensure(Dir),
    {ok, Socket} = gen_tcp:listen(0, [{ip, {127, 0, 0, 1}}]),
    {ok, {_, Port}} = inet:sockname(Socket),
    gen_tcp:close(Socket),
    Server = spawn_link(fun() ->
        etodo_web:start(Port, <<"127.0.0.1">>,
          list_to_binary(filename:join(Dir, "server_cert.pem")),
          list_to_binary(filename:join(Dir, "server_key.pem")))
    end),
    try
        wait_ready(Port, 100),
        {200, Headers0, Page0} = web_get(Port, Token, "/protected"),
        ?assertEqual("no-store", proplists:get_value("cache-control", Headers0)),
        ?assertEqual("text/html; charset=utf-8", proplists:get_value("content-type", Headers0)),
        ?assertNotEqual(nomatch, binary:match(Page0, <<"<h2>Frukt &amp; grönt</h2>"/utf8>>)),
        ?assertNotEqual(nomatch, binary:match(Page0, <<"Protected lists">>)),
        ?assertNotEqual(nomatch, binary:match(Page0, <<"href=\"/protected\" aria-current=\"page\"">>)),
        ?assertNotEqual(nomatch, binary:match(Page0, <<"href=\"/messages#chat\"">>)),
        {200, _, Messages} = web_get(Port, Token, "/messages"),
        ?assertNotEqual(nomatch, binary:match(Messages, <<"href=\"/protected\"">>)),
        {200, _, Report} = web_get(Port, Token, "/work-log"),
        ?assertNotEqual(nomatch, binary:match(Report, <<"href=\"/protected\"">>)),
        Fields = [{"csrf", Csrf}, {"list", "Private"},
                  {"password", "web vault password"}, {"confirm", "web vault password"}],
        {403, _, _} = web_post(Port, Token, [{"action", "protect"},
                                             {"list", "Private"}, {"csrf", "bad"}]),
        ?assertEqual(unprotected, eTodoDB:vaultInfo("u", "Private")),
        {200, SavedHeaders, ProtectedPage} = web_post(Port, Token, [{"action", "protect"} | Fields]),
        ?assertEqual("text/html; charset=utf-8", proplists:get_value("content-type", SavedHeaders)),
        ?assertNotEqual(nomatch, binary:match(ProtectedPage, <<"Saved.">>)),
        ?assertNotEqual(nomatch, binary:match(ProtectedPage, <<"data-vault-remaining=">>)),
        ?assertEqual(nomatch, binary:match(ProtectedPage, <<">Unlock</button>">>)),
        {200, _, SessionData} = web_get(Port, Token, "/protected/session"),
        Lifetime = maps:get(<<"remaining">>, json:decode(SessionData)),
        ?assert(Lifetime > 590 andalso Lifetime =< 600),
        ?assertEqual(undefined, eTodoDB:getTodo(1)),
        {200, _, OtherPage} = web_get(Port, OtherToken, "/?list=Private"),
        ?assertEqual(nomatch, binary:match(OtherPage, <<"private title">>)),
        ?assertNotEqual(nomatch, binary:match(OtherPage, <<"List locked. ">>)),
        ?assertNotEqual(nomatch, binary:match(OtherPage, <<"href=\"/protected?list=Private\"">>)),
        ?assertEqual(nomatch, binary:match(OtherPage, <<"id=\"new-secret\"">>)),
        ?assertEqual(nomatch, binary:match(OtherPage, <<"autofocus">>)),
        {200, _, UnlockPage} = web_get(Port, OtherToken, "/protected?list=Private"),
        ?assertNotEqual(nomatch, binary:match(UnlockPage, <<"id=\"selected-list\"><h2>Private</h2>">>)),
        ?assertNotEqual(nomatch, binary:match(UnlockPage, <<">Unlock</button>">>)),
        ?assertNotEqual(nomatch, binary:match(UnlockPage,
            <<"autocomplete=\"current-password\" required maxlength=\"4096\" autofocus>">>)),
        ?assertMatch({match, _}, re:run(UnlockPage,
            <<"<form method=\"post\" action=\"/protected\" autocomplete=\"off\">"
              "<input type=\"hidden\" name=\"csrf\" value=\"[^\"]+\">"
              "<input type=\"hidden\" name=\"action\" value=\"unlock\">">>)),
        {200, _, OpenPage} = web_get(Port, Token, "/?list=Private"),
        ?assertNotEqual(nomatch, binary:match(OpenPage, <<"private title">>)),
        ?assertNotEqual(nomatch, binary:match(OpenPage, <<"data-protected-task=\"true\"">>)),
        ?assertNotEqual(nomatch, binary:match(OpenPage, <<"id=\"new-secret\"">>)),
        ?assertNotEqual(nomatch, binary:match(OpenPage, <<"id=\"quick-description\"">>)),
        ?assertNotEqual(nomatch, binary:match(OpenPage, <<"<details id=\"new-todo\">">>)),
        ?assertMatch({match, _}, re:run(OpenPage,
            <<"<input (?=[^>]*id=\"todo-filter\")(?=[^>]*\\bautofocus\\b)[^>]*>">>)),
        ?assertEqual(1, length(binary:matches(OpenPage, <<" autofocus">>))),
        ?assertEqual(nomatch, binary:match(OtherPage, <<"id=\"quick-description\"">>)),
        CreateFields = [{"csrf", Csrf}, {"list", "Private"}, {"status", "Planning"},
                        {"priority", "Low"}, {"description", "inline password test"},
                        {"progress", "0"}, {"estimate", "0"}, {"remaining", "0"},
                        {"secret", "inline secret"}],
        {303, QuickHeaders, _} = web_post(Port, Token, "/todo/create",
                               lists:keyreplace("secret", 1, CreateFields, {"secret", ""})),
        {match, [QuickId]} = re:run(proplists:get_value("location", QuickHeaders),
            <<"^/\\?list=Private&task=([0-9]+)&focus=add#quick-description$">>,
            [{capture, [1], list}]),
        ?assert(eTodoDB:isProtected(list_to_integer(QuickId))),
        {303, CreatedHeaders, _} = web_post(Port, Token, "/todo/create", CreateFields),
        Location = proplists:get_value("location", CreatedHeaders),
        {match, [UidString]} = re:run(Location,
            <<"^/\\?list=Private&task=([0-9]+)&focus=add#quick-description$">>,
            [{capture, [1], list}]),
        {200, _, CreatedPage} = web_get(Port, Token, Location),
        ?assertMatch({match, _}, re:run(CreatedPage,
            <<"<input (?=[^>]*id=\"quick-description\")(?=[^>]*\\bautofocus\\b)[^>]*>">>)),
        ?assertEqual(1, length(binary:matches(CreatedPage, <<" autofocus">>))),
        {200, _, OrdinaryPage} = web_get(Port, Token, "/?list=Work"),
        ?assertEqual(nomatch, binary:match(OrdinaryPage, <<"autofocus">>)),
        InlineUid = list_to_integer(UidString),
        {200, _, CreatedOrder} = web_get(Port, Token, "/todo/order?list=Private&all=1"),
        ?assertMatch([_, _ | _], json:decode(CreatedOrder)),
        ?assertEqual([list_to_binary(UidString), list_to_binary(QuickId)],
                     lists:sublist(json:decode(CreatedOrder), 2)),
        ?assertEqual({ok, <<"inline secret">>}, eTodoVault:with_context({web, Token},
                        fun() -> eTodoDB:getSecret(InlineUid) end)),
        ?assertEqual([], mnesia:dirty_read(taskSecret, InlineUid)),
        {ok, OtherSettings} = eTodoMistAuth:settings_data(OtherToken),
        OtherCsrf = maps:get(<<"csrf">>, json:decode(OtherSettings)),
        {ok, OrdinaryUid} = eTodoMistAuth:create_task(
            OtherToken, OtherCsrf, <<"All tasks">>, <<"Planning">>, <<"Low">>,
            <<"ordinary task before locked siblings">>, <<>>, <<"0">>, <<>>, <<"0">>, <<"0">>),
        {200, _, OrdinaryOrder} = web_get(Port, OtherToken, "/todo/order?list=All%20tasks&all=1"),
        ?assertEqual(OrdinaryUid, hd(json:decode(OrdinaryOrder))),
        ?assertEqual([], eTodoVault:with_context({web, OtherToken},
            fun() -> eTodoDB:getTodos("u", "Private") end)),
        EditFields = [{"uid", UidString}, {"lists", "Private"} | CreateFields],
        {303, _, _} = web_post(Port, Token, "/todo/update",
                               lists:keyreplace("secret", 1, EditFields, {"secret", "updated"})),
        {303, _, _} = web_post(Port, Token, "/todo/update",
                               lists:keyreplace("secret", 1, EditFields, {"secret", ""})),
        ?assertEqual({ok, <<"updated">>}, eTodoVault:with_context({web, Token},
                        fun() -> eTodoDB:getSecret(InlineUid) end)),
        {400, _, _} = web_post(Port, Token, "/todo/create",
                               lists:keyreplace("list", 1, CreateFields, {"list", "Work"})),
        check_web_adoption(Port, Token, OtherToken, Csrf),
        {200, _, SavedSecretPage} = web_post(Port, Token,
                              [{"action", "secret"}, {"csrf", Csrf},
                               {"list", "Private"}, {"task", "1"},
                               {"secret", "web secret & <quoted>"}]),
        ?assertNotEqual(nomatch, binary:match(SavedSecretPage,
            <<"href=\"/?list=Private\" autofocus>Open tasks / add task</a>">>)),
        ?assertNotEqual(nomatch, binary:match(SavedSecretPage, <<"id=\"task-secret\"">>)),
        ?assertMatch({match, _}, re:run(SavedSecretPage,
            <<"action=\"/protected\" autocomplete=\"off\">"
              "<input type=\"hidden\" name=\"csrf\" value=\"[^\"]+\">"
              "<input type=\"hidden\" name=\"action\" value=\"secret\">">>)),
        {200, _, VaultOverview} = web_get(Port, Token, "/protected?list=Private"),
        ?assertEqual(nomatch, binary:match(VaultOverview, <<"private title">>)),
        ?assertEqual(nomatch, binary:match(VaultOverview, <<"id=\"task-secret\"">>)),
        ?assertNotEqual(nomatch, binary:match(VaultOverview,
            <<"href=\"/?list=Private\" autofocus>Open tasks / add task</a>">>)),
        {200, _, SecretPage} = web_get(Port, Token, "/protected?list=All%20tasks&task=1"),
        ?assertEqual(nomatch, binary:match(SecretPage, <<"autofocus">>)),
        ?assertNotEqual(nomatch, binary:match(SecretPage,
                            <<"<h3 class=\"h5 mt-2 text-break\">private title</h3>">>)),
        ?assertNotEqual(nomatch, binary:match(SecretPage,
                            <<"<label for=\"task-secret\">Secret / Password</label>">>)),
        ?assertEqual(nomatch, binary:match(SecretPage, <<"inline password test">>)),
        ?assertEqual(nomatch, binary:match(SecretPage, <<"&amp;task=">>)),
        ?assertMatch({match, _}, re:run(SecretPage,
            <<"id=\"task-secret\"[^>]*name=\"secret\"[^>]*type=\"password\"">>)),
        ?assertNotEqual(nomatch, binary:match(SecretPage, <<"web secret &amp; &lt;quoted&gt;">>)),
        ?assertMatch({match, _}, re:run(SecretPage,
            <<"id=\"task-secret\"[^>]*><button [^>]*"
              "form=\"task-secret-generator\"[^>]*>">>)),
        ?assertMatch({match, _}, re:run(SecretPage,
            <<"<button (?=[^>]*form=\"task-secret-generator\")(?=[^>]*\\bdisabled\\b)[^>]*>">>)),
        [{200, _, _} = web_get(Port, Token, Script) || Script <- [
            "/assets/gleam/etodo_secret_field/etodo_secret_field_init.mjs",
            "/assets/gleam/etodo_secret_field/etodo_secret_field.mjs",
            "/assets/gleam/etodo_secret_field/gleam.mjs"]],
        Generate = [{"action", "generate"}, {"list", "Private"}, {"task", "1"}],
        {403, _, _} = web_post(Port, Token, [{"csrf", "bad"} | Generate]),
        {200, GeneratedHeaders, GeneratedPage} = web_post(Port, Token, [{"csrf", Csrf} | Generate]),
        ?assertEqual("no-store", proplists:get_value("cache-control", GeneratedHeaders)),
        ?assertMatch({match, _}, re:run(GeneratedPage,
            <<"<button (?=[^>]*form=\"task-secret-generator\")(?=[^>]*\\bdisabled\\b)[^>]*>">>)),
        {match, [Generated]} = re:run(GeneratedPage,
            <<"id=\"task-secret\"[^>]*value=\"([^\"]*)\"">>,
            [{capture, [1], binary}]),
        Password = binary:replace(Generated, <<"&amp;">>, <<"&">>, [global]),
        ?assertMatch({match, _}, re:run(Password, <<"^[A-Za-z0-9!@#$%&*-]{15}$">>)),
        [?assertMatch({match, _}, re:run(Password, Pattern)) ||
         Pattern <- [<<"[A-Z]">>, <<"[a-z]">>, <<"[0-9]">>, <<"[!@#$%&*-]">>]],
        ?assertEqual({ok, <<"web secret & <quoted>">>},
                     eTodoVault:with_context({web, Token}, fun() -> eTodoDB:getSecret(1) end)),
        ?assertNotEqual(nomatch, binary:match(SecretPage, <<"data-secret-copy">>)),
        {200, _, NormalPage} = web_get(Port, Token, "/?list=Private"),
        ?assertEqual(nomatch, binary:match(NormalPage, <<"web secret">>)),
        ?assertEqual({ok, nil}, eTodoMistAuth:update_task(
            Token, Csrf, <<"1">>, <<"Planning">>, <<"High">>,
            <<"private title">>, <<"web edited notes">>, <<"25">>, <<>>,
            <<"40">>, <<"20">>, [<<"Private">>])),
        ?assertEqual({ok, <<"web secret & <quoted>">>},
                     eTodoVault:with_context({web, Token}, fun() -> eTodoDB:getSecret(1) end)),
        {ok, NewUidBin} = eTodoMistAuth:create_task(
            Token, Csrf, <<"Private">>, <<"Planning">>, <<"Low">>,
            <<"task without secret">>, <<>>, <<"0">>, <<>>, <<"0">>, <<"0">>),
        NewUid = binary_to_integer(NewUidBin),
        {ok, <<>>} = eTodoVault:with_context(
                      {web, Token}, fun() -> eTodoDB:getSecret(NewUid) end),
        Stale = eTodoVault:with_context(
                  {web, Token}, fun() -> eTodoDB:getTodo(NewUid) end),
        ?assertEqual({ok, nil}, eTodoMistAuth:delete_task(Token, Csrf, NewUidBin)),
        ?assertThrow({vault_error, task_not_found},
                     eTodoVault:with_context({web, Token},
                       fun() -> eTodoDB:updateTodoNoLocks(Stale) end)),
        ?assertEqual([], mnesia:dirty_read(todo, NewUid)),
        {ok, <<>>} = eTodoVault:with_context({web, Token}, fun() -> eTodoDB:getSecret(3) end),
        {200, _, _} = web_post(Port, Token, [{"action", "lock"}, {"csrf", Csrf}]),
        {200, _, LockedPage} = web_get(Port, Token, "/protected?list=Private&task=1"),
        ?assertEqual(nomatch, binary:match(LockedPage, <<"web secret">>)),
        ?assertEqual(nomatch, binary:match(LockedPage, <<"private title">>)),
        {200, _, _} = web_post(Port, Token, [{"action", "unlock"} | Fields]),
        ?assertEqual({ok, <<"web secret & <quoted>">>},
                     eTodoVault:with_context({web, Token},
                                            fun() -> eTodoDB:getSecret(1) end)),
        ok = eTodoMistAuth:logout(Token),
        ?assertEqual(undefined, eTodoVault:with_context({web, Token},
                                            fun() -> eTodoDB:getTodo(1) end))
    after
        unlink(Server),
        Monitor = monitor(process, Server),
        exit(Server, shutdown),
        receive {'DOWN', Monitor, process, Server, _} -> ok end,
        gen_server:stop(Auth),
        inets:stop(httpc, etodo_vault_test),
        application:unset_env(eTodo, user)
    end.

check_web_adoption(Port, Token, OtherToken, Csrf) ->
    {ok, Push} = eTodoPush:start_link(),
    Locks = spawn_link(fun lock_fixture/0),
    true = register(ePeerLock, Locks),
    {ok, Stream} = ssl:connect("127.0.0.1", Port,
                               [binary, {active, false}, {verify, verify_none}], 3000),
    %% Capture any attempted peer event, without connecting actual peers.
    true = register(ePeerEM, self()),
    try
        [{"cookie", Cookie}] = headers(Port, OtherToken),
        ok = ssl:send(Stream, ["GET /events HTTP/1.1\r\nHost: 127.0.0.1:",
                               integer_to_list(Port), "\r\nCookie: ", Cookie, "\r\n\r\n"]),
        wait_subscriber(Push, 100),
        Subject = 'gleam@erlang@process':new_subject(),
        nil = eTodoPush:subscribe("u", Subject),
        QuickFields = [{"csrf", Csrf}, {"list", "Private"}, {"status", "Planning"},
                       {"priority", "Low"}, {"description", "stay in open list"},
                       {"progress", "0"}, {"estimate", "0"}, {"remaining", "0"}],
        QuickBody = uri_string:compose_query(
                      [{K, unicode:characters_to_list(V)} || {K, V} <- QuickFields]),
        {200, _, QuickItem} = web_request(post,
            {url(Port, "/todo/create"),
             [{"x-etodo-fetch", "1"} | headers(Port, Token)],
             "application/x-www-form-urlencoded", QuickBody}),
        ?assertNotEqual(nomatch, binary:match(QuickItem, <<"stay in open list">>)),
        ?assertNotEqual(nomatch, binary:match(QuickItem, <<"data-protected-task=\"true\"">>)),
        ?assertMatch({match, _}, re:run(QuickItem,
            <<"href=\"/protected\\?list=Private&amp;task=[0-9]+#task-secret\"">>)),
        {match, [QuickUid]} = re:run(QuickItem, <<"id=\"task-([0-9]+)\"">>,
                                    [{capture, [1], binary}]),
        {200, _, QuickOrder} = web_get(Port, Token, "/todo/order?list=Private&all=1"),
        ?assertEqual(QuickUid, hd(json:decode(QuickOrder))),
        assert_no_vault_event(Subject),
        Edit = fun(Id) -> eTodoMistAuth:update_task(
            Token, Csrf, Id, <<"Planning">>, <<"High">>, <<"private edit">>, <<>>,
            <<"0">>, <<>>, <<"15">>, <<"10">>, [<<"Private">>]) end,
        Shared = eTodoDB:getTodo(4),
        Lists = eTodoDB:getLists("u", 4),
        Time = eTodoDB:getTime("4"),
        ?assertEqual({error, list_to_binary(eTodoVault:error_text(protected_task_cannot_be_shared))},
                     Edit(<<"4">>)),
        ?assertEqual(Shared, eTodoDB:getTodo(4)),
        ?assertEqual(Lists, eTodoDB:getLists("u", 4)),
        ?assertEqual(Time, eTodoDB:getTime("4")),
        ?assertEqual({ok, nil}, Edit(<<"2">>)),
        ?assertEqual([], mnesia:dirty_read(todo, 2)),
        ?assertEqual([], mnesia:dirty_read(logTime, "2")),
        ?assertEqual({15, 10}, eTodoVault:with_context({web, Token},
                                   fun() -> eTodoDB:getTime("2") end)),
        receive {notify, {todoUpdated, _, _, _}} -> error(private_peer_event)
        after 0 -> ok end,
        read_vault_event(Stream, <<>>),
        {200, _, Order} = web_get(Port, OtherToken, "/todo/order?list=All%20tasks&all=1"),
        ?assertNot(lists:member(<<"2">>, json:decode(Order)))
    after
        unregister(ePeerEM),
        ssl:close(Stream),
        Locks ! stop,
        gen_server:stop(Push)
    end.

assert_no_vault_event(Subject) ->
    case 'gleam@erlang@process':'receive'(Subject, 200) of
        {ok, <<"reports">>} -> assert_no_vault_event(Subject);
        Result -> ?assertEqual({error, nil}, Result)
    end.

lock_fixture() ->
    receive
        {'$gen_call', From, {getLocks, _, _, _}} ->
            gen_server:reply(From, ok), lock_fixture();
        {'$gen_cast', {releaseLocks, _, _, _}} -> lock_fixture();
        stop -> ok
    end.

wait_subscriber(_, 0) -> error(no_event_subscriber);
wait_subscriber(Push, N) ->
    case map_size(sys:get_state(Push)) of
        0 -> timer:sleep(20), wait_subscriber(Push, N - 1);
        _ -> ok
    end.

read_vault_event(Stream, Bytes) ->
    case binary:match(Bytes, <<"event: vaults\n">>) of
        nomatch ->
            {ok, Chunk} = ssl:recv(Stream, 0, 3000),
            read_vault_event(Stream, <<Bytes/binary, Chunk/binary>>);
        _ -> ok
    end.

wait_ready(_, 0) -> error(vault_web_not_ready);
wait_ready(Port, Attempts) ->
    case ssl:connect("127.0.0.1", Port, [{verify, verify_none}], 100) of
        {ok, Socket} -> ssl:close(Socket);
        {error, _} -> timer:sleep(20), wait_ready(Port, Attempts - 1)
    end.

web_get(Port, Token, Path) ->
    web_request(get, {url(Port, Path), headers(Port, Token)}).

web_post(Port, Token, Fields) ->
    web_post(Port, Token, "/protected", Fields).

web_post(Port, Token, Path, Fields) ->
    Body = uri_string:compose_query(
             [{K, unicode:characters_to_list(V)} || {K, V} <- Fields]),
    web_request(post, {url(Port, Path), headers(Port, Token),
                       "application/x-www-form-urlencoded", Body}).

web_request(Method, Request) ->
    {ok, {{_, Status, _}, Headers, Body}} = httpc:request(
        Method, Request, [{ssl, [{verify, verify_none}]}, {autoredirect, false},
                          {timeout, 10000}],
        [{body_format, binary}], etodo_vault_test),
    {Status, Headers, Body}.

url(Port, Path) -> "https://127.0.0.1:" ++ integer_to_list(Port) ++ Path.
headers(Port, Token) ->
    [{"cookie", "etodo_session_" ++ integer_to_list(Port) ++ "=" ++ binary_to_list(Token)}].

gui_workflow() ->
    ?assertEqual(ok, eTodoDB:unlockList("u", "Private", <<"web vault password">>)),
    wx:new(),
    Frame = wxFrame:new(wx:null(), ?wxID_ANY, "Vault test"),
    try
        {ok, Copier} = eTodoVaultGui:copy_secret(Frame, "copy check"),
        Copier ! cancel,
        ?assertEqual("copy check", clipboard_text()),
        Clipboard = wxClipboard:get(),
        true = wxClipboard:open(Clipboard),
        true = wxClipboard:setData(Clipboard, wxTextDataObject:new([{text, "new copy"}])),
        wxClipboard:close(Clipboard),
        eTodoVaultGui:clear_clipboard("copy check"),
        ?assertEqual("new copy", clipboard_text()),
        eTodoVaultGui:clear_clipboard("new copy"),
        ?assertEqual("", clipboard_text()),
        exercise_dialog(Frame, 3, "", "optional secret"),
        ?assertEqual({ok, <<"optional secret">>}, eTodoDB:getSecret(3)),
        exercise_dialog(Frame, 1, "web secret & <quoted>", "replacement"),
        ?assertEqual({ok, <<"replacement">>}, eTodoDB:getSecret(1)),
        exercise_work_log(Frame)
    after
        wxFrame:destroy(Frame),
        wx:destroy()
    end.

exercise_work_log(Frame) ->
    Xrc = wxXmlResource:get(),
    wxXmlResource:initAllHandlers(Xrc),
    true = wxXmlResource:load(Xrc, filename:join(code:priv_dir(eTodo), "eTodo.xrc")),
    Dialog = wxDialog:new(),
    true = wxXmlResource:loadDialog(Xrc, Dialog, Frame, "logWorkDlg"),
    try
        State = #guiState{frame = Frame, logWorkDlg = Dialog, user = "u",
                          activeTodo = {#etodo{uidDB = 1}, 0}},
        Desc = wxXmlResource:xrcctrl(Dialog, "workDesc", wxTextCtrl),
        Spent = wxXmlResource:xrcctrl(Dialog, "timeSpent", wxStaticText),
        Hours = wxXmlResource:xrcctrl(Dialog, "workHours", wxSpinCtrl),
        _ = eTodoDB:logWork("u", "1", date(), 5, 15),
        _ = eTodoDB:saveWorkDesc("1", "private work log", true, false),
        Open = eGuiEvents:logWorkButtonEvent(undefined, undefined, Frame, State),
        Switched = Open#guiState{activeTodo = {#etodo{uidDB = 2}, 1}},
        Switched = eGuiEvents:workDateEvent(undefined, undefined, Frame, Switched),
        ?assertEqual("private work log", wxTextCtrl:getValue(Desc)),
        ?assertNotEqual("", tooltip(Spent)),
        wxTextCtrl:changeValue(Desc, "edited private work"),
        OriginalPublic = eTodoDB:getWorkDescAll("2"),
        Closed = eGuiEvents:logWorkOkEvent(undefined, undefined, Frame, Switched),
        ?assertEqual("edited private work", eTodoDB:getWorkDesc("1")),
        ?assertEqual(OriginalPublic, eTodoDB:getWorkDescAll("2")),
        Reopened = eGuiEvents:openWorkLog(1, Closed),
        ok = eTodoDB:lockVaults(),
        Scrubbed = eGuiEvents:logWorkOkEvent(undefined, undefined, Frame, Reopened),
        ?assertEqual(undefined, Scrubbed#guiState.logWorkTask),
        ?assertNot(wxDialog:isShown(Dialog)),
        ?assertEqual("", wxTextCtrl:getValue(Desc)),
        ?assertEqual("", wxStaticText:getLabel(Spent)),
        ?assertEqual("", tooltip(Spent)),
        ?assertEqual(0, wxSpinCtrl:getValue(Hours)),
        Scrubbed = eGuiEvents:workDateEvent(undefined, undefined, Frame, Scrubbed),
        ?assertNot(wxDialog:isShown(Dialog)),
        ?assertEqual(OriginalPublic, eTodoDB:getWorkDescAll("2"))
    after wxDialog:destroy(Dialog)
    end.

tooltip(Window) ->
    Tip = wxWindow:getToolTip(Window),
    case wx:is_null(Tip) of
        true -> "";
        false -> wxToolTip:getTip(Tip)
    end.

clipboard_text() ->
    Clipboard = wxClipboard:get(),
    true = wxClipboard:open(Clipboard),
    Data = wxTextDataObject:new(),
    try
        case wxClipboard:getData(Clipboard, Data) of
            true -> wxTextDataObject:getText(Data);
            false -> ""
        end
    after
        wxTextDataObject:destroy(Data),
        wxClipboard:close(Clipboard)
    end.

exercise_dialog(Frame, Uid, Expected, Replacement) ->
    Env = wx:get_env(),
    Parent = self(),
    Worker = spawn_monitor(fun() ->
        wx:set_env(Env),
        Dialog = wait_dialog(Frame, 100),
        try
            Inputs = [wx:typeCast(C, wxTextCtrl) ||
                         C <- wxWindow:getChildren(Dialog),
                         wxWindow:getWindowStyleFlag(C) band ?wxTE_PASSWORD =/= 0],
            [Input] = Inputs,
            ?assertEqual(Expected, wxTextCtrl:getValue(Input)),
            wxTextCtrl:changeValue(Input, Replacement),
            Parent ! gui_checked,
            wxDialog:endModal(Dialog, ?wxID_OK)
        catch Class:Reason:Stack ->
            wxDialog:endModal(Dialog, ?wxID_CANCEL),
            erlang:raise(Class, Reason, Stack)
        end
    end),
    State = #guiState{frame = Frame, activeTodo = {#etodo{uidDB = Uid}, 0}},
    State = eTodoVaultGui:secret(State),
    {Pid, Ref} = Worker,
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok;
        {'DOWN', Ref, process, Pid, Reason} -> error({gui_failed, Reason})
    after 10000 -> error(gui_timeout)
    end,
    receive gui_checked -> ok after 1000 -> error(gui_not_checked) end.

wait_dialog(_, 0) -> error(dialog_not_opened);
wait_dialog(Frame, Attempts) ->
    case wxWindow:getChildren(Frame) of
        [Child | _] ->
            Dialog = wx:typeCast(Child, wxDialog),
            case wxDialog:isModal(Dialog) of
                true -> Dialog;
                false -> timer:sleep(20), wait_dialog(Frame, Attempts - 1)
            end;
        [] -> timer:sleep(20), wait_dialog(Frame, Attempts - 1)
    end.

authenticated_encryption_test() ->
    Key = crypto:strong_rand_bytes(32),
    Payload = eTodoVault:encrypt(Key, {task, 1}, #{secret => <<"value">>}),
    ?assertEqual({ok, #{secret => <<"value">>}},
                 eTodoVault:decrypt(Key, {task, 1}, Payload)),
    ?assertEqual({error, authentication_failed},
                 eTodoVault:decrypt(Key, {task, 2}, Payload)),
    {1, N, C, <<Byte, Rest/binary>>} = Payload,
    ?assertEqual({error, authentication_failed},
                 eTodoVault:decrypt(Key, {task, 1},
                                    {1, N, C, <<(Byte bxor 1), Rest/binary>>})),
    ?assertNotEqual(Payload, eTodoVault:encrypt(Key, {task, 1},
                                              #{secret => <<"value">>})).
