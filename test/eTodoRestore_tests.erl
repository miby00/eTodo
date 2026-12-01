-module(eTodoRestore_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("eTodo/include/eTodo.hrl").

desktop_cannot_restore_raw_mnesia_backups_test() ->
    %% Desktop recovery goes through DB validation, not raw schema restore.
    {ok, {eGuiEvents, [{imports, Imports}]}} =
        beam_lib:chunks(code:which(eGuiEvents), [imports]),
    ?assertNot(lists:member({mnesia, restore, 2}, Imports)).

mixed_restore_peer_exports_test() ->
    %% Never stop or attach to a running database. Use a RAM-only schema.
    no = mnesia:system_info(is_running),
    case application:load(mnesia) of
        ok -> ok;
        {error, {already_loaded, mnesia}} -> ok
    end,
    Previous = application:get_env(mnesia, schema_location),
    application:set_env(mnesia, schema_location, ram),
    try
        ok = application:start(mnesia),
        try check_exports()
        after ok = application:stop(mnesia)
        end
    after
        case Previous of
            undefined -> application:unset_env(mnesia, schema_location);
            {ok, Value} -> application:set_env(mnesia, schema_location, Value)
        end
    end.

check_exports() ->
    false = mnesia:system_info(use_dir),
    {atomic, ok} = mnesia:create_table(todo, [{attributes, record_info(fields, todo)}]),
    {atomic, ok} = mnesia:create_table(vaultTask,
                          [{attributes, record_info(fields, vaultTask)}]),
    Public = #todo{uid = 2, sharedWith = ["owner", "peer"]},
    Private = Public#todo{uid = 1, description = "legacy plaintext"},
    mnesia:dirty_write(Public),
    mnesia:dirty_write(Private),
    mnesia:dirty_write(#vaultTask{uid = 1, vaultId = {"owner", "private"}}),
    Exports = [getAllTodos, {getTodosSharedWith, "owner", "peer"}],
    [ ?assertEqual({reply, [Public], state},
                   eTodoDB:handle_call(Request, unused, state)) || Request <- Exports ],
    {atomic, ok} = mnesia:delete_table(vaultTask),
    [ ?assertEqual({reply, [], state},
                   eTodoDB:handle_call(Request, unused, state)) || Request <- Exports ],
    ok.
