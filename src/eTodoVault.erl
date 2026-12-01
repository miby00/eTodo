-module(eTodoVault).

-export([prepare/3, derive/3, unwrap/2, context/0, with_context/2,
         encrypt/3, decrypt/3, write/1, delete/1, match/1, read/2,
         protect/2, unprotect/1, task_vault/1, list_vault/2, key/1,
         protected/1, sensitive/1, validate_private/1, error_text/1]).

-include_lib("eTodo/include/eTodo.hrl").

-define(ITERATIONS, 600000).

error_text(vault_locked) -> "Unlock the protected list with its secret password first.";
error_text(incorrect_password) -> "The secret password is incorrect.";
error_text(empty_password) -> "A non-empty secret password is required.";
error_text(already_protected) -> "This list is already protected.";
error_text(not_protected) -> "This list is not protected.";
error_text(invalid_list) -> "Select a custom task list, not All tasks or Inbox.";
error_text(protected_task_cannot_be_shared) ->
    "Protected tasks cannot be shared. Remove all sharing before protecting the list.";
error_text(protected_reminder_cannot_export) ->
    "Remove active, email and command reminders before protecting this list.";
error_text(task_belongs_to_another_vault) ->
    "A task cannot belong to two differently protected lists.";
error_text(secret_requires_protected_task) ->
    "Protect the task's list before adding a secret.";
error_text(remove_secrets_before_unprotecting) ->
    "Remove all secret/password fields before removing list protection.";
error_text(unprotect_before_deleting) ->
    "Remove protection before deleting or renaming this list.";
error_text(protected_membership_required) ->
    "Remove list protection before moving a protected task out of its vault.";
error_text(password_mismatch) -> "The secret passwords do not match.";
error_text(task_not_found) -> "The protected task no longer exists.";
error_text(task_changed) -> "The task changed. Reload before saving.";
error_text(task_lock_failed) -> "Could not lock the task for editing. No changes were saved.";
error_text(linked_content) ->
    "Remove linked files and images before protecting the list; their files are not encrypted.";
error_text({vault_corrupt, _}) ->
    "Encrypted data failed authentication. No plaintext fallback was used.";
error_text(_) -> "The protected-list operation failed. No protection was removed.".

context() ->
    case get(etodo_vault_session) of
        undefined -> {desktop, self()};
        Context -> Context
    end.

with_context(Context, Fun) ->
    Previous = get(etodo_vault_session),
    put(etodo_vault_session, Context),
    try Fun()
    after
        case Previous of
            undefined -> erase(etodo_vault_session);
            _ -> put(etodo_vault_session, Previous)
        end
    end.

prepare(User, List, Password) ->
    Salt = crypto:strong_rand_bytes(16),
    Derived = derive(Password, Salt, ?ITERATIONS),
    Key = crypto:strong_rand_bytes(32),
    Id = {User, List},
    {#vault{id = Id, salt = Salt, iterations = ?ITERATIONS,
            wrappedKey = encrypt(Derived, {vault_key, Id}, Key)}, Key}.

derive(Password, Salt, Iterations) ->
    crypto:pbkdf2_hmac(sha256, unicode:characters_to_binary(Password),
                      Salt, Iterations, 32).

unwrap(#vault{id = Id, wrappedKey = Wrapped}, Derived) ->
    decrypt(Derived, {vault_key, Id}, Wrapped).

encrypt(Key, Identity, Value) ->
    Nonce = crypto:strong_rand_bytes(12),
    AAD = term_to_binary({etodo_vault, 1, Identity}),
    {Cipher, Tag} = crypto:crypto_one_time_aead(
                      aes_256_gcm, Key, Nonce, term_to_binary(Value), AAD, true),
    {1, Nonce, Cipher, Tag}.

decrypt(Key, Identity, {1, Nonce, Cipher, Tag})
  when is_binary(Key), byte_size(Key) =:= 32,
       is_binary(Nonce), byte_size(Nonce) =:= 12,
       is_binary(Cipher), is_binary(Tag), byte_size(Tag) =:= 16 ->
    AAD = term_to_binary({etodo_vault, 1, Identity}),
    case crypto:crypto_one_time_aead(
           aes_256_gcm, Key, Nonce, Cipher, AAD, Tag, false) of
        error -> {error, authentication_failed};
        Plain ->
            try {ok, binary_to_term(Plain, [safe])}
            catch error:badarg -> {error, invalid_payload}
            end
    end;
decrypt(_Key, _Identity, _Payload) ->
    {error, unsupported_encryption}.

key(Id) ->
    case get(etodo_vault_access) of
        Access when is_map(Access) ->
            case maps:find(Id, Access) of
                {ok, Key} -> Key;
                error -> mnesia:abort(vault_locked)
            end;
        _ -> mnesia:abort(vault_locked)
    end.

task_vault(Uid0) ->
    Uid = normalize_uid(Uid0),
    case mnesia:read(vaultTask, Uid, read) of
        [#vaultTask{vaultId = Id}] -> Id;
        [] -> undefined
    end.

list_vault(User, Parent) when is_integer(Parent) ->
    case task_vault(Parent) of
        {User, _} = Id -> Id;
        _ -> undefined
    end;
list_vault(User, List) ->
    case mnesia:read(vault, {User, List}, read) of
        [#vault{id = Id}] -> Id;
        [] -> undefined
    end.

protected(Uid) ->
    task_vault(Uid) =/= undefined.

sensitive(todo) -> true;
sensitive(taskSecret) -> true;
sensitive(workDesc) -> true;
sensitive(logTime) -> true;
sensitive(logWork) -> true;
sensitive(alarmCfg) -> true;
sensitive(_) -> false.

uid(#todo{uid = Uid}) -> Uid;
uid(#taskSecret{uid = Uid}) -> Uid;
uid(#workDesc{uid = Uid}) -> normalize_uid(Uid);
uid(#logTime{uid = Uid}) -> normalize_uid(Uid);
uid(#logWork{uid = Uid}) -> normalize_uid(Uid);
uid(#alarmCfg{uid = Uid}) -> normalize_uid(Uid).

normalize_uid(Uid) when is_list(Uid) ->
    try list_to_integer(Uid)
    catch error:badarg -> Uid
    end;
normalize_uid(Uid) -> Uid.

write(Object = #userCfg{userName = User, lists = Lists0}) ->
    Lists = case Lists0 of undefined -> []; _ -> Lists0 end,
    Vaults = mnesia:match_object(#vault{id = {User, '_'}, _ = '_'}),
    case lists:all(fun(#vault{id = {_, Name}}) -> lists:member(Name, Lists) end,
                   Vaults) of
        true -> mnesia:write(Object);
        false -> mnesia:abort(unprotect_before_deleting)
    end;
write(Object = #userInfo{userName = User, uid = Uid, parent = Parent}) ->
    case list_vault(User, Parent) of
        undefined -> ok;
        Id -> adopt(Uid, Id)
    end,
    ensure_task_access(Uid),
    mnesia:write(Object);
write(Object) ->
    Table = element(1, Object),
    case sensitive(Table) of
        false -> mnesia:write(Object);
        true ->
            case task_vault(uid(Object)) of
                undefined when Table =:= taskSecret ->
                    mnesia:abort(secret_requires_protected_task);
                undefined -> mnesia:write(Object);
                Id ->
                    validate_private(Object),
                    K = {Id, Table, uid(Object)},
                    Old = objects(K),
                    New = case Table of
                              logWork ->
                                  [Object | [R || R <- Old,
                                     log_identity(R) =/= log_identity(Object)]];
                              alarmCfg ->
                                  [Object | [R || R <- Old,
                                     R#alarmCfg.userName =/= Object#alarmCfg.userName]];
                              _ -> [Object]
                          end,
                    mnesia:write(#vaultData{key = K,
                                           payload = encrypt(key(Id), K, New)})
            end
    end.

log_identity(#logWork{userName = User, date = Date}) -> {User, Date}.

validate_private(#todo{sharedWith = Shares, owner = Owner,
                       description = Description, comment = Comment}) ->
    case Shares =:= undefined orelse Shares =:= [] orelse Shares =:= [Owner] of
        true -> ok;
        false -> mnesia:abort(protected_task_cannot_be_shared)
    end,
    Text = unicode:characters_to_binary(
             [text(Description), text(Comment)]),
    case binary:match(Text, [<<"linkedFiles">>, <<"file:">>, <<"![" >>,
                             <<"<img">>]) of
        nomatch -> ok;
        _ -> mnesia:abort(linked_content)
    end;
validate_private(#alarmCfg{emailReminder = Email, execCmd = Cmd,
                           startDate = Start}) ->
    case Start =:= undefined andalso Email =/= true
         andalso (Cmd =:= undefined orelse Cmd =:= "") of
        true -> ok;
        false -> mnesia:abort(protected_reminder_cannot_export)
    end;
validate_private(_) -> ok.

text(undefined) -> <<>>;
text(Value) -> Value.

ensure_task_access(Uid) ->
    case task_vault(Uid) of
        undefined -> ok;
        Id -> key(Id), ok
    end.

objects({Id, _, _} = K) ->
    Key = key(Id),
    case mnesia:read(vaultData, K, write) of
        [] -> [];
        [#vaultData{payload = Payload}] ->
            case decrypt(Key, K, Payload) of
                {ok, Objects} -> Objects;
                {error, Reason} -> mnesia:abort({vault_corrupt, Reason})
            end
    end.

delete(undefined) -> ok;
delete(#todo{uid = Uid} = Object) ->
    case task_vault(Uid) of
        undefined -> mnesia:delete_object(Object);
        Id ->
            key(Id),
            Rows = mnesia:match_object(#vaultData{key = {Id, '_', Uid}, _ = '_'}),
            [mnesia:delete({vaultData, K}) || #vaultData{key = K} <- Rows],
            %% Keep the binding so a stale edit cannot resurrect plaintext.
            ok
    end;
delete(Object = #userInfo{uid = Uid}) ->
    ensure_task_access(Uid),
    mnesia:delete_object(Object);
delete(Object) ->
    Table = element(1, Object),
    case sensitive(Table) of
        false -> mnesia:delete_object(Object);
        true ->
            case task_vault(uid(Object)) of
                undefined -> mnesia:delete_object(Object);
                Id ->
                    K = {Id, Table, uid(Object)},
                    Remaining = lists:delete(Object, objects(K)),
                    case Remaining of
                        [] -> mnesia:delete({vaultData, K});
                        _ -> mnesia:write(#vaultData{
                               key = K, payload = encrypt(key(Id), K, Remaining)})
                    end
            end
    end.

read(Table, Key) ->
    case sensitive(Table) of
        false -> mnesia:read(Table, Key, read);
        true when Table =:= logWork ->
            match(setelement(2, pattern(Table), Key));
        true ->
            case task_vault(Key) of
                undefined -> mnesia:read(Table, Key, read);
                Id ->
                    Access = get(etodo_vault_access),
                    case is_map(Access) andalso maps:is_key(Id, Access) of
                        true ->
                            [R || R <- objects({Id, Table, normalize_uid(Key)}),
                                  element(2, R) =:= Key];
                        false -> []
                    end
            end
    end.

pattern(todo) -> #todo{_ = '_'};
pattern(taskSecret) -> #taskSecret{_ = '_'};
pattern(workDesc) -> #workDesc{_ = '_'};
pattern(logTime) -> #logTime{_ = '_'};
pattern(logWork) -> #logWork{_ = '_'};
pattern(alarmCfg) -> #alarmCfg{_ = '_'}.

match(Pattern) ->
    Table = element(1, Pattern),
    Plain = mnesia:match_object(Pattern),
    case sensitive(Table) of
        false -> Plain;
        true ->
            Access = case get(etodo_vault_access) of
                         M when is_map(M) -> M;
                         _ -> #{}
                     end,
            Encrypted = lists:flatmap(
              fun(Id) ->
                  Entries = mnesia:match_object(
                              #vaultData{key = {Id, Table, '_'}, _ = '_'}),
                  lists:flatmap(fun(#vaultData{key = K}) -> objects(K) end, Entries)
              end, maps:keys(Access)),
            Spec = ets:match_spec_compile([{Pattern, [], ['$_']}]),
            Plain ++ ets:match_spec_run(Encrypted, Spec)
    end.

protect(Vault = #vault{id = {User, List} = Id}, Key) ->
    case mnesia:read(vault, Id, write) of
        [] -> ok;
        _ -> mnesia:abort(already_protected)
    end,
    Access = get(etodo_vault_access),
    put(etodo_vault_access, maps:put(Id, Key, Access)),
    Roots = mnesia:match_object(#userInfo{userName = User, parent = List, _ = '_'}),
    mnesia:write(Vault),
    [adopt(Uid, Id) || #userInfo{uid = Uid} <- Roots],
    ok.

adopt(Uid, Id) ->
    key(Id),
    case task_vault(Uid) of
        Id -> ok;
        undefined ->
            %% Create the binding before walking children, so cycles terminate.
            mnesia:write(#vaultTask{uid = Uid, vaultId = Id}),
            Tables = [todo, workDesc, logTime, logWork, alarmCfg],
            lists:foreach(fun(Table) -> migrate(Table, Uid) end, Tables),
            Children = mnesia:match_object(#userInfo{parent = Uid, _ = '_'}),
            [adopt(Child, Id) || #userInfo{uid = Child} <- Children],
            ok;
        _ -> mnesia:abort(task_belongs_to_another_vault)
    end.

migrate(Table, Uid) ->
    Index = case Table of logWork -> #logWork.uid; _ -> 2 end,
    Values = case is_integer(Uid) of
                 true -> [Uid, integer_to_list(Uid)];
                 false -> [Uid]
             end,
    Rows = lists:flatmap(fun(Value) ->
               mnesia:match_object(setelement(Index, pattern(Table), Value))
           end, Values),
    lists:foreach(fun(R) ->
                      validate_private(R),
                      write(R),
                      mnesia:delete_object(R)
                  end, Rows).

unprotect(Id) ->
    key(Id),
    Entries = mnesia:match_object(#vaultData{key = {Id, '_', '_'}, _ = '_'}),
    case lists:any(fun(#vaultData{key = {_, Table, _}}) ->
                           Table =:= taskSecret
                   end, Entries) of
        true -> mnesia:abort(remove_secrets_before_unprotecting);
        false -> ok
    end,
    lists:foreach(fun(#vaultData{key = K}) ->
                      [mnesia:write(R) || R <- objects(K)],
                      mnesia:delete({vaultData, K})
                  end, Entries),
    Bindings = mnesia:match_object(#vaultTask{vaultId = Id, _ = '_'}),
    [mnesia:delete_object(B) || B <- Bindings],
    mnesia:delete({vault, Id}),
    ok.
