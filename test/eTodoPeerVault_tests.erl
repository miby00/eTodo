-module(eTodoPeerVault_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("eTodo/include/eTodo.hrl").

peer_vault_test_() ->
    {setup, fun setup/0, fun cleanup/1,
     fun(_) -> {timeout, 60, fun inbound_updates/0} end}.

setup() ->
    application:stop(mnesia),
    Dir = ".etodo-peer-test-" ++ integer_to_list(erlang:unique_integer([positive])),
    application:set_env(mnesia, dir, Dir),
    application:set_env(eTodo, mode, "noGui"),
    ok = mnesia:create_schema([node()]),
    {ok, _} = application:ensure_all_started(mnesia),
    {ok, Pid} = eTodoDB:start_link(),
    unlink(Pid),
    Dir.

cleanup(Dir) ->
    gen_server:stop(eTodoDB),
    application:stop(mnesia),
    mnesia:delete_schema([node()]),
    file:del_dir_r(Dir),
    application:unset_env(mnesia, dir),
    application:unset_env(eTodo, mode).

inbound_updates() ->
    User = "u",
    Private = #todo{uid = 11, owner = User, description = "original"},
    PrivateInfo = #userInfo{uid = 11, userName = User, parent = "Private", row = 0},
    {atomic, ok} = mnesia:transaction(fun() ->
        mnesia:write(#userCfg{userName = User, lists = ["Private"]}),
        mnesia:write(Private),
        mnesia:write(PrivateInfo)
    end),
    ok = eTodoDB:protectList(User, "Private", <<"passphrase">>),
    Incoming = Private#todo{description = "remote", createTime = {{2025,1,1},{0,0,0}}},
    Diff = #diff{uid = 11, diff = [{#todo.comment, "remote comment"}]},
    Gui = #guiState{user = User, activeTodo = {undefined, -1}},
    NoGui = Gui#guiState{mode = noGui},
    ?assertEqual(Private, eTodoDB:getTodo(11)),
    Check = fun() ->
        ?assertEqual(undefined, eTodoDB:getPeerTodo(11)),
        [?assertEqual({noreply, Gui}, eTodo:handle_cast({todoUpdated, "peer", T}, Gui))
         || T <- [Incoming, Diff]],
        [?assertEqual({noreply, NoGui}, eTodoNoGui:handle_cast({todoUpdated, "peer", T}, NoGui))
         || T <- [Incoming, Diff]],
        [?assertEqual({noreply, Gui}, eTodo:handle_cast(
             {checkConflict, User, "peer", undefined, {{2024,1,1},{0,0,0}}, Snapshots}, Gui))
         || Snapshots <- [{[], [Incoming]}, {[Incoming], [Incoming]}, {[Incoming], []}]],
        ?assertEqual([], mnesia:dirty_read(todo, 11)),
        ?assertEqual([PrivateInfo], mnesia:dirty_read(userInfo, User))
    end,
    Check(),
    ?assertEqual(Private, eTodoDB:getTodo(11)),
    ok = eTodoDB:lockVaults(),
    Check(),
    ok = eTodoDB:unlockList(User, "Private", <<"passphrase">>),
    ?assertEqual(Private, eTodoDB:getTodo(11)),
    Public = #todo{uid = 22, owner = User, comment = "public"},
    ?assertMatch({created, Public, 0}, eTodoDB:addPeerTodo(User, Public)),
    ?assertEqual(ignored, eTodoDB:addPeerTodo(User, Public#todo{comment = "stale"})),
    Public2 = Public#todo{comment = "changed"},
    ?assertEqual({updated, Public2},
                 eTodoDB:applyPeerTodo(User, eTodoDB:calcDiff(Public2, Public))),
    ?assertEqual(Public2, eTodoDB:getPeerTodo(22)),
    ?assertEqual(ignored, eTodoDB:applyPeerTodo(User, #diff{uid = 99, diff = []})),
    ?assertEqual(ignored, eTodoDB:applyPeerTodo(User,
                               #diff{uid = 22, diff = [{#todo.uid, 11}]})),
    ?assertEqual([], mnesia:dirty_read(todo, 11)),
    ?assertEqual({noreply, Gui}, eTodo:handle_cast({todoUpdated, User, #todo{uid = 99}}, Gui)),
    ?assertEqual(undefined, eTodoDB:getPeerTodo(99)),
    _ = eTodoDB:delTodo(11, User),
    ?assertEqual(undefined, eTodoDB:getTodo(11)),
    ?assertEqual(ignored, eTodoDB:addPeerTodo(User, Incoming)),
    ?assertEqual(ignored, eTodoDB:applyPeerTodo(User, Incoming)),
    ?assertEqual(undefined, eTodoDB:getTodo(11)),
    ?assertEqual([], mnesia:dirty_match_object(#userInfo{uid = 11, _ = '_'})).
