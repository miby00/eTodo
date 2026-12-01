-module(eTodoRestore).

-export([restore/2]).

-include_lib("eTodo/include/eTodo.hrl").

%% Read a full snapshot once. Never reopen the selected path after checking it,
%% and never import schema or replica configuration from a desktop backup.
restore(Path, Tables) ->
    case mnesia:traverse_backup(Path, mnesia_backup, unused, read_only,
                                fun collect/2, {#{}, []}) of
        {ok, {Schema, Rows}} ->
            case mnesia:transaction(fun() -> replace(Tables, Schema, Rows) end) of
                {atomic, ok} -> ok;
                {aborted, unsafe_vault} -> {error, unsafe_vault};
                {aborted, incompatible_schema} -> {error, incompatible_schema};
                {aborted, _} -> {error, restore_failed}
            end;
        {error, _} -> {error, unreadable_backup}
    end.

collect({schema, schema, _}, Acc) -> {[], Acc};
collect({schema, Table, Props}, {Schema, Rows}) ->
    {[], {Schema#{Table => Props}, Rows}};
collect(Row, {Schema, Rows}) -> {[], {Schema, [Row | Rows]}}.

replace(Tables, Schema, Rows) ->
    VaultTables = [vault, vaultTask, vaultData, taskSecret],
    Missing = lists:sort(Tables -- maps:keys(Schema)),
    require((Missing =:= [] orelse Missing =:= lists:sort(VaultTables))
            andalso (maps:keys(Schema) -- Tables) =:= [], incompatible_schema),
    lists:foreach(fun(Table) -> mnesia:write_lock_table(Table) end, Tables),
    maps:foreach(fun(Table, Props) ->
        require(lists:all(fun(K) ->
            proplists:get_value(K, Props) =:= mnesia:table_info(Table, K)
        end, [attributes, type, record_name]), incompatible_schema)
    end, Schema),
    OldBindings = mnesia:match_object(#vaultTask{_ = '_'}),
    OldVaults = mnesia:match_object(#vault{_ = '_'}),
    lists:foreach(fun(Table) ->
        [mnesia:delete({Table, K}) || K <- mnesia:all_keys(Table)]
    end, Tables),
    lists:foreach(fun(Row) ->
        require(is_tuple(Row) andalso tuple_size(Row) > 2 andalso
                maps:is_key(element(1, Row), Schema), incompatible_schema),
        write_row(Row)
    end, Rows),
    %% All writes are still private to this transaction. A rejection rolls
    %% back both the deletes and the replacements, without publishing events.
    lists:foreach(fun(Old) ->
        require(mnesia:read(element(1, Old), element(2, Old)) =:= [Old], unsafe_vault)
    end, OldVaults ++ OldBindings),
    lists:foreach(fun check_row/1, Rows).

write_row(Cfg = #userCfg{webPassword = Password}) ->
    mnesia:write(Cfg#userCfg{webPassword = eTodoPassword:protect(Password)});
write_row(Row) -> mnesia:write(Row).

check_row(#vault{id = {_, _}, salt = Salt, iterations = N, wrappedKey = Wrapped}) ->
    require(is_binary(Salt) andalso byte_size(Salt) =:= 16 andalso
            N =:= 600000 andalso encrypted(Wrapped), unsafe_vault);
check_row(#vault{}) -> mnesia:abort(unsafe_vault);
check_row(#vaultTask{uid = Uid, vaultId = Id}) ->
    require(is_integer(Uid) andalso mnesia:read(vault, Id) =/= [], unsafe_vault);
check_row(#vaultData{key = {Id, Table, Uid}, payload = Payload}) ->
    require(is_integer(Uid) andalso eTodoVault:sensitive(Table) andalso encrypted(Payload)
            andalso eTodoVault:task_vault(Uid) =:= Id
            andalso mnesia:read(vault, Id) =/= [], unsafe_vault);
check_row(#vaultData{}) -> mnesia:abort(unsafe_vault);
check_row(#taskSecret{}) -> mnesia:abort(unsafe_vault);
check_row(#userInfo{userName = User, uid = Uid, parent = Parent}) ->
    case eTodoVault:list_vault(User, Parent) of
        undefined -> ok;
        Id -> require(eTodoVault:task_vault(Uid) =:= Id, unsafe_vault)
    end;
check_row(#logWork{uid = Uid}) -> require(not eTodoVault:protected(Uid), unsafe_vault);
check_row(Row) ->
    require(not eTodoVault:sensitive(element(1, Row)) orelse
            not eTodoVault:protected(element(2, Row)), unsafe_vault).

encrypted({1, Nonce, Cipher, Tag}) ->
    is_binary(Nonce) andalso byte_size(Nonce) =:= 12 andalso
    is_binary(Cipher) andalso byte_size(Cipher) > 0 andalso
    is_binary(Tag) andalso byte_size(Tag) =:= 16;
encrypted(_) -> false.

require(true, _) -> ok;
require(false, Reason) -> mnesia:abort(Reason).
