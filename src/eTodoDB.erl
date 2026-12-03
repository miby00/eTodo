%%%-------------------------------------------------------------------
%%% @author Mikael Bylund <mikael.bylund@gmail.com>
%%% @copyright (C) 2012, Mikael Bylund
%%% @doc
%%%
%%% @end
%%% Created : 13 Jun 2012 by mikael <mikael.bylund@gmail.com>
%%%-------------------------------------------------------------------
-module(eTodoDB).

-behaviour(gen_server).

%% API
-export([start_link/0,
         stop/0,

         addReminder/1,
         addTodo/2,
         appendToPage/5,
         getMessages/1,
         getMessages/2,
         getMessagesFromOrTo/2,
         getMessageList/3,
         getMessageSummary/2,
         assignLists/3,
         clearUndo/0,
         delMessages/2,
         delMessagesFromOrTo/2,
         delTodo/2,
         delTodo/3,
         delTodo/4,
         delReminder/1,
         getAllTodos/0,
         getAllUserInfos/0,
         getConnections/0,
         getConnection/1,
         updatePeerLastSeen/2,
         removeStaleConnections/2,
         getColumns/1,
         getETodos/5,
         getETodos/6,
         countTodos/2,
         getLists/2,
         getLoggedWork/2,
         getLoggedWork/3,
         getAllLoggedWork/1,
         getAllLoggedWorkInt/1,
         getAllLoggedWorkDate/1,
         getReminder/2,
         getReminders/1,
         getRow/2,
         getSubTodos/1,
         getTime/1,
         getTodo/1,
         getPeerTodo/1,
         applyPeerTodo/2,
         addPeerTodo/2,
         getTodos/2,
         getTodosSharedWith/2,
         getUsers/0,
         getWorkDesc/1,
         getWorkDescAll/1,
         hasSubTodo/1,
         insertTodo/2,
         logWork/5,
         moveDown/4,
         moveTo/4,
         setTodoOrder/3,
         moveUp/4,
         moveTodosToTaskList/3,
         newTodo/1,
         readListCfg/2,
         readListCfg/3,
         readUserCfg/1,
         redo/0,
         removeConnection/1,
         saveListCfg/3,
         saveListCfg/4,
         saveTime/3,
         saveUserCfg/1,
         saveWorkDesc/4,
         updateConnection/1,
         updateTodo/2,
         editTask/6,
         updateTodoNoDiff/2,
         updateTodoNoLocks/1,
         undo/0,
         undoStatus/0]).

%% Exported for unit testing.
-export([calcDiff/2, applyDiff/2]).
-export([restoreBackup/1]).
-export([protectList/3, unlockList/3, unprotectList/2, lockVaults/0,
         vaultInfo/2, taskVaultList/2, isProtected/1, getSecret/1, saveSecret/2,
         vaultLifetime/0, vaultLifetime/2, vaultUnlocked/2, revokeVaults/0, format_status/1,
         addVaultTodo/5, editTask/7]).

%% gen_server callbacks
-export([init/1,
         handle_call/3,
         handle_cast/2,
         handle_info/2,
         terminate/2,
         code_change/3]).

-export([appendColumn/1,
         appendColumns/2]).

-define(SERVER, ?MODULE).

-define(Columns, [{uid,         0, ?uid},
                  {status,      1, ?status},
                  {priority,    2, ?prio},
                  {owner,       3, ?owner},
                  {dueTime,     4, ?dueTime},
                  {description, 5, ?description},
                  {comment,     6, ?comment},
                  {sharedWith,  7, ?sharedWith},
                  {createTime,  8, ?createTime},
                  {doneTime,    9, ?doneTimestamp}]).

-include_lib("eTodo/include/eTodo.hrl").
-include_lib("inets/include/mod_auth.hrl").

-record(state, {undo = [], redo = [], opType = normal, vaultKeys = #{}}).
-record(peerSeen, {userName, lastSeen}).

-import(eTodoUtils, [makeStr/1, toStr/1, toStr/2, col/2, default/2]).

%%%===================================================================
%%% API
%%%===================================================================

%%--------------------------------------------------------------------
%% @doc
%% Starts the server
%%
%% @spec start_link() -> {ok, Pid} | ignore | {error, Error}
%% @end
%%--------------------------------------------------------------------
start_link() ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

stop() ->
    gen_server:cast(?MODULE, stop).

dbCall(Request) ->
    case gen_server:call(?MODULE, {vault_call, eTodoVault:context(), Request},
                         60000) of
        {error, {vault, Reason}} ->
            throw({vault_error, Reason});
        {aborted, Reason} ->
            throw({vault_error, Reason});
        Reply -> Reply
    end.

protectList(User, List, Password) ->
    case unicode:characters_to_binary(Password) of
        <<>> -> {error, empty_password};
        _ ->
            {Vault, Key} = eTodoVault:prepare(User, List, Password),
            case dbCall({protectList, Vault, Key}) of
                ok -> protectionChanged(User), ok;
                Error -> Error
            end
    end.

unlockList(User, List, Password) ->
    case vaultInfo(User, List) of
        {protected, Vault = #vault{salt = Salt, iterations = Iterations}} ->
            Derived = eTodoVault:derive(Password, Salt, Iterations),
            case eTodoVault:unwrap(Vault, Derived) of
                {ok, Key} -> dbCall({unlockList, Vault, Key});
                {error, _} -> {error, incorrect_password}
            end;
        unprotected -> {error, not_protected}
    end.

unprotectList(User, List) ->
    case dbCall({unprotectList, {User, List}}) of
        ok -> protectionChanged(User), ok;
        Error -> Error
    end.

protectionChanged(User) ->
    eTodoPush:notify(User, <<"vaults">>),
    case whereis(eTodo) of
        undefined -> ok;
        Pid when Pid =:= self() -> ok;
        _ -> gen_server:cast(eTodo, protectedListsChanged)
    end.

lockVaults() ->
    dbCall(lockVaults).

vaultLifetime() ->
    dbCall(vaultLifetime).

vaultLifetime(User, List) ->
    dbCall({vaultLifetime, {User, List}}).

vaultUnlocked(User, List) ->
    dbCall({vaultUnlocked, User, List}).

revokeVaults() ->
    dbCall(revokeVaults).

restoreBackup(Path) ->
    gen_server:call(?MODULE, {restoreBackup, Path}, infinity).

vaultInfo(User, List) ->
    dbCall({vaultInfo, User, List}).

taskVaultList(User, Uid) ->
    dbCall({taskVaultList, User, Uid}).

isProtected(Uid) ->
    dbCall({isProtected, Uid}).

getSecret(Uid) ->
    dbCall({getSecret, Uid}).

saveSecret(Uid, Secret) ->
    dbCall({saveSecret, Uid, unicode:characters_to_binary(Secret)}).

format_status(Status) ->
    maps:map(fun(_Name, _Value) -> redacted end, Status).

updateConnection(ConCfg) ->
    dbCall({updateConnection, ConCfg}).

removeConnection(ConCfg) ->
    dbCall({removeConnection, ConCfg}).

addReminder(AlarmCfg) ->
    reportsChanged(dbCall({addReminder, AlarmCfg})).

addTodo(UserInfo, Todo) when Todo#todo.uid =/= undefined ->
    reportsChanged(dbCall({addTodo, toList(UserInfo), Todo})).

addVaultTodo(Info, Todo, Estimate, Remaining, Secret) ->
    reportsChanged(dbCall({addVaultTodo, Info, Todo, Estimate, Remaining, Secret})).

appendToPage(User, Type, From, To, Html) ->
    gen_server:cast(?MODULE, {appendToPage, User, Type, From, To, Html}).

getMessages(User) ->
    dbCall({getMessages, User}).

getMessages(User, Type) ->
    dbCall({getMessages, User, Type}).

getMessagesFromOrTo(User, FromOrTo) ->
    dbCall({getMessagesFromOrTo, User, FromOrTo}).

%% Returns [{Timestamp, Type, From, To, Html}], oldest first.
getMessageList(User, Types, FromOrTo) ->
    dbCall({getMessageList, User, Types, FromOrTo}).

%% Returns #{Type => {LatestMs, NewerThanSinceCount}} without unzipping.
getMessageSummary(User, SinceMs) ->
    dbCall({getMessageSummary, User, SinceMs}).

assignLists(User, Uid, Lists) ->
    dbCall({assignLists, User, Uid, Lists}).

delMessages(User, Type) ->
    dbCall({delMessages, User, Type}).

delMessagesFromOrTo(User, FromOrTo) ->
    dbCall({delMessagesFromOrTo, User, FromOrTo}).

delReminder(AlarmCfg) ->
    reportsChanged(dbCall({delReminder, AlarmCfg})).

delTodo(Uid, User) ->
    privateOrPublic(Uid, {delTodo, Uid}, fun() -> delPublicTodo(Uid, User) end).

delPublicTodo(Uid, User) ->
    case catch ePeerLock:getLock(Uid, User) of
        {'EXIT', _} ->
            ErrorTxt = io_lib:format("Failed to get lock for task: ~p~n", [Uid]),
            eTodo:systemEntry(system, ErrorTxt);
        _ ->
            reportsChanged(dbCall({delTodo, Uid})),
            ePeerLock:releaseLock(Uid, User)
    end.

delTodo(Uid, Parent, User) ->
    privateOrPublic(Uid, {delTodo, Uid, toList(Parent)},
                    fun() -> delPublicTodo(Uid, Parent, User) end).

delPublicTodo(Uid, Parent, User) ->
    case catch ePeerLock:getLock(Uid, User) of
        {'EXIT', _} ->
            ErrorTxt = io_lib:format("Failed to get lock for task: ~p~n", [Uid]),
            eTodo:systemEntry(system, ErrorTxt);
        _ ->
            reportsChanged(
              dbCall({delTodo, Uid, toList(Parent)})),
            ePeerLock:releaseLock(Uid, User)
    end.

delTodo(Uid, Parent, User, RemoveAll) ->
    privateOrPublic(Uid, {delTodo, Uid, toList(Parent), RemoveAll},
                    fun() -> delPublicTodo(Uid, Parent, User, RemoveAll) end).

delPublicTodo(Uid, Parent, User, RemoveAll) ->
    case catch ePeerLock:getLock(Uid, User) of
        {'EXIT', _} ->
            ErrorTxt = io_lib:format("Failed to get lock for task: ~p~n", [Uid]),
            eTodo:systemEntry(system, ErrorTxt);
        _ ->
            reportsChanged(
              dbCall({delTodo, Uid, toList(Parent), RemoveAll})),
            ePeerLock:releaseLock(Uid, User)
    end.

getAllTodos() ->
    dbCall(getAllTodos).

getAllUserInfos() ->
    dbCall(getAllUserInfos).

getConnections() ->
    dbCall(getConnections).

getConnection(User) ->
    dbCall({getConnection, User}).

updatePeerLastSeen(User, LastSeen) ->
    dbCall({updatePeerLastSeen, User, LastSeen}).

removeStaleConnections(Cutoff, ProtectedUsers) ->
    dbCall({removeStaleConnections, Cutoff, ProtectedUsers}).

getColumns(User) ->
    dbCall({getColumns, User}).

getETodos(User, List, Filter, SearchText, Cfg) ->
    getETodos(User, List, Filter, SearchText, Cfg, undefined).

%% Keep is the uid of a task that is returned even if the filter or search
%% would hide it, or undefined.
getETodos(User, ?defInbox, Filter, SearchText, Cfg, Keep) ->
    getETodos(User, ?defTaskList, [?assigned | Filter], SearchText, Cfg, Keep);
getETodos(User, List, Filter, SearchText, Cfg, undefined) ->
    dbCall({getETodos, User, List, Filter, SearchText, Cfg});
getETodos(User, List, Filter, SearchText, Cfg, Keep) ->
    dbCall({getETodos, User, List, Filter, SearchText, Cfg,
                              Keep}).

%% Number of tasks in a list, without filter.
countTodos(User, ?defInbox) ->
    length(getETodos(User, ?defInbox, [], "", undefined));
countTodos(User, List) ->
    dbCall({countTodos, User, List}).

getLists(User, Uid) ->
    dbCall({getLists, User, Uid}).

getWorkDesc(Uid) ->
    dbCall({getWorkDesc, Uid}).

getWorkDescAll(Uid) ->
    dbCall({getWorkDescAll, Uid}).

getTime(Uid) ->
    dbCall({getTime, Uid}).

getLoggedWork(User, Uid, Date) ->
    dbCall({getLoggedWork, User, Uid, Date}).

getLoggedWork(User, Date) ->
    dbCall({getLoggedWork, User, Date}).

getAllLoggedWork(Uid) ->
    dbCall({getAllLoggedWork, Uid}).

getAllLoggedWorkInt(Uid) ->
    dbCall({getAllLoggedWorkInt, Uid}).

getAllLoggedWorkDate(Uid) ->
    dbCall({getAllLoggedWorkDate, Uid}).

getReminder(User, Uid) ->
    dbCall({getReminder, User, Uid}).

getReminders(User) ->
    dbCall({getReminders, User}).

getRow(User, List) ->
    dbCall({getRow, User, toList(List)}).

getTodo(Uid) ->
    dbCall({getTodo, Uid}).

getTodos(User, List) ->
    dbCall({getTodos, User, toList(List)}).

getTodosSharedWith(User1, User2) ->
    dbCall({getTodosSharedWith, User1, User2}).

getUsers() ->
    dbCall(getUsers).

getSubTodos(Uid) ->
    dbCall({getSubTodos, Uid}).

hasSubTodo(Uid) ->
    dbCall({hasSubTodo, Uid}).

insertTodo(UserInfo, Todo) ->
    reportsChanged(
      dbCall({insertTodo, toList(UserInfo), Todo})).

logWork(User, Uid, Date, Hours, Minutes) ->
    reportsChanged(
      dbCall({logWork, User, Uid, Date, Hours, Minutes})).

moveUp(User, Parent, Uid1, Uid2) ->
    dbCall({moveUp, User, toList(Parent), Uid1, Uid2}).

moveDown(User, Parent, Uid1, Uid2) ->
    dbCall({moveDown, User, toList(Parent), Uid1, Uid2}).

moveTo(User, Parent, Uid, BeforeUid) ->
    dbCall({moveTo, User, toList(Parent), Uid, BeforeUid}).

%% Puts the tasks of a list in the given order; tasks missing from Order keep
%% their relative order after the listed ones.
setTodoOrder(User, Parent, Order) ->
    dbCall({setTodoOrder, User, toList(Parent), Order}).

newTodo(#todo{uid = Uid}) ->
    (getTodo(Uid) == undefined);
newTodo(#diff{uid = Uid}) ->
    (getTodo(Uid) == undefined).

readListCfg(UserName, ColumnName, Key) ->
    dbCall({readListCfg, UserName, ColumnName, Key}).

readListCfg(UserName, Key) ->
    dbCall({readListCfg, UserName, Key}).

readUserCfg(UserName) ->
    dbCall({readUserCfg, UserName}).

moveTodosToTaskList(User, ToList, FromLists) ->
    dbCall({moveTodosToTaskList, User, ToList, FromLists}).

saveListCfg(UserName, ColumnName, Key, Value) ->
    dbCall({saveListCfg, UserName, ColumnName, Key, Value}).

saveListCfg(UserName, Key, Value) ->
    dbCall({saveListCfg, UserName, Key, Value}).

saveUserCfg(UserCfg) ->
    dbCall({saveUserCfg, UserCfg}).

saveWorkDesc(Uid, Desc, ShowInWL, ShowInTL) ->
    reportsChanged(
      dbCall({saveWorkDesc, Uid, Desc, ShowInWL, ShowInTL})).

saveTime(Uid, Estimate, Remaining) ->
    reportsChanged(
      dbCall({saveTime, Uid, Estimate, Remaining})).

%% Lets the GUI reload the visible Work log, Time log or Schedule.
reportsChanged(Result) ->
    gen_server:cast(eTodo, reportsChanged),
    eTodoPush:broadcast(<<"reports">>),
    Result.

%% Conflict resolution must not recreate a removed task or use a GUI vault grant.
updateTodoNoDiff(User, Todo = #todo{sharedWith = Users}) ->
    Users2 = default(Users, []),
    case catch ePeerLock:getLocks(Todo#todo.uid, User, Users2) of
        {'EXIT', _} ->
            ErrorTxt = io_lib:format("Failed to get lock for task: ~p~n",
                                     [Todo#todo.uid]),
            eTodo:systemEntry(system, ErrorTxt),
            ignored;
        _ ->
            try peerWrite(User, Todo, existing) of
                {updated, Todo} = Result ->
                    notifyPeers(User, Users2, Todo),
                    Result;
                ignored -> ignored
            after ePeerLock:releaseLocks(Todo#todo.uid, User, Users2)
            end
    end.

getPeerTodo(Uid) ->
    gen_server:call(?MODULE, {getPeerTodo, Uid}, 60000).

applyPeerTodo(User, Update) ->
    peerWrite(User, Update, upsert).

addPeerTodo(User, Todo) ->
    peerWrite(User, Todo, new).

peerWrite(User, Update, Mode) ->
    case gen_server:call(?MODULE, {peerWrite, User, Update, Mode}, 60000) of
        ignored -> ignored;
        Result -> reportsChanged(Result)
    end.

updateTodo(User, Todo = #todo{sharedWith = Users})
  when Todo#todo.uid =/= undefined ->
    privateOrPublic(Todo#todo.uid, {updateTodo, Todo},
                    fun() -> updatePublicTodo(User, Todo, Users) end).

editTask(User, Original, Todo,
         Estimate, Remaining, Lists) ->
    editTask(User, Original, Todo, Estimate, Remaining, Lists, <<>>).

editTask(User, Original = #todo{uid = Uid, sharedWith = Shares}, Todo,
         Estimate, Remaining, Lists, Secret) ->
    Private = isProtected(Uid),
    Request = {editTask, User, Original, Private, Todo, Estimate, Remaining, Lists, Secret},
    case Private of
        true -> reportsChanged(dbCall(Request));
        false ->
            Users = default(Shares, []),
            case catch ePeerLock:getLocks(Uid, User, Users) of
                ok ->
                    try
                        case reportsChanged(dbCall(Request)) of
                            private -> ok;
                            #diff{diff = []} -> ok;
                            Diff -> notifyPeers(User, Users, Diff)
                        end
                    after ePeerLock:releaseLocks(Uid, User, Users)
                    end;
                _ -> throw({vault_error, task_lock_failed})
            end
    end.

updatePublicTodo(User, Todo, Users) ->
    Users2 = default(Users, []),
    case catch ePeerLock:getLocks(Todo#todo.uid, User, Users2) of
        {'EXIT', _} ->
            ErrorTxt = io_lib:format("Failed to get lock for task: ~p~n",
                                     [Todo#todo.uid]),
            eTodo:systemEntry(system, ErrorTxt);
        _ ->
            Diff = reportsChanged(dbCall({updateTodo, Todo})),
            case Diff of
                #diff{diff = []} ->
                    %% No difference, do not send todoUpdated signal.
                    ok;
                _ ->
                    %% Calculated diff, send to other peer.
                    notifyPeers(User, Users2, Diff)
            end,
            ePeerLock:releaseLocks(Todo#todo.uid, User, Users2)
    end.

privateOrPublic(Uid, Request, Public) ->
    case isProtected(Uid) of
        true -> reportsChanged(dbCall(Request));
        false -> Public()
    end.

updateTodoNoLocks(Todo) when Todo#todo.uid =/= undefined ->
    reportsChanged(dbCall({updateTodo, Todo}));
updateTodoNoLocks(Todo) when Todo#diff.uid =/= undefined ->
    reportsChanged(dbCall({updateTodo, Todo})).

notifyPeers(User, Users, Todo) ->
    Uid = element(2, Todo),
    case isProtected(Uid) of
        true -> ok;
        false -> ePeerEM:todoUpdated(User, Users, Todo)
    end.

clearUndo() ->
    dbCall(clearUndo).

undo() ->
    reportsChanged(dbCall(undo)).

undoStatus() ->
    dbCall(undoStatus).

redo() ->
    reportsChanged(dbCall(redo)).

appendColumn(Table) ->
    appendColumns(Table, [undefined]).

appendColumns(_Table, []) ->
    ok;
appendColumns(Table, Columns) ->
    eLog:log(debug, ?MODULE, appendColumns, [Table, Columns],
             "Appending columns.", ?LINE),
    Fun = fun(X) ->
                  list_to_tuple(tuple_to_list(X) ++ Columns)
          end,
    mnesia:transform_table(Table, Fun, recordInfo(Table)).

deleteColumns(Table, Len) ->
    eLog:log(debug, ?MODULE, deleteColumns, [Table, Len],
             "Deleting columns.", ?LINE),
    Fun = fun(X) ->
                  list_to_tuple(lists:sublist(tuple_to_list(X), 1, Len))
          end,
    mnesia:transform_table(Table, Fun, recordInfo(Table)).

recordInfo(todo)        -> record_info(fields, todo);
recordInfo(alarmCfg)    -> record_info(fields, alarmCfg);
recordInfo(userInfo)    -> record_info(fields, userInfo);
recordInfo(userCfg)     -> record_info(fields, userCfg);
recordInfo(listCfg)     -> record_info(fields, listCfg);
recordInfo(conCfg)      -> record_info(fields, conCfg);
recordInfo(peerSeen)    -> record_info(fields, peerSeen);
recordInfo(logWork)     -> record_info(fields, logWork);
recordInfo(logTime)     -> record_info(fields, logTime);
recordInfo(workDesc)    -> record_info(fields, workDesc);
recordInfo(messages)    -> record_info(fields, messages);
recordInfo(vault)       -> record_info(fields, vault);
recordInfo(vaultTask)   -> record_info(fields, vaultTask);
recordInfo(vaultData)   -> record_info(fields, vaultData);
recordInfo(taskSecret)  -> record_info(fields, taskSecret);
recordInfo(httpd_user)  -> record_info(fields, httpd_user);
recordInfo(httpd_group) -> record_info(fields, httpd_group).

%%%===================================================================
%%% gen_server callbacks
%%%===================================================================

%%--------------------------------------------------------------------
%% @private
%% @doc
%% Initializes the server
%%
%% @spec init(Args) -> {ok, State} |
%%                     {ok, State, Timeout} |
%%                     ignore |
%%                     {stop, Reason}
%% @end
%%--------------------------------------------------------------------
databaseTables() ->
    [todo, userInfo, conCfg, peerSeen, userCfg, logWork, logTime,
                      workDesc, listCfg, alarmCfg, httpd_user, httpd_group,
                      messages, vault, vaultTask, vaultData, taskSecret].

init([]) ->
    ExistingTables = mnesia:system_info(tables),
    TablesToCreate = databaseTables(),
    PDlg = createProgressDialog(),
    createTables(ExistingTables, [schema]),
    waitForTables(TablesToCreate, PDlg, 0),
    createTables(ExistingTables, TablesToCreate),
    mnesia:wait_for_tables(TablesToCreate, 30000),
    case migratePeerLastSeen() of
        {atomic, ok} ->
            checkAndRepair(),
            protectWebPasswords(),
            {ok, _} = mnesia:subscribe({table, todo, simple}),
            updateProgressDialog(PDlg, 30),
            {ok, #state{}};
        {aborted, Reason} ->
            {stop, {peerSeenMigrationFailed, Reason}}
    end.

createProgressDialog() ->
    case application:get_env(eTodo, mode) of
        {ok, "noGui"} ->
            undefined;
        _ ->
            wx:new(),
            wxProgressDialog:new("eTodo", "Creating tables...", [{maximum, 30}])
    end.

updateProgressDialog(undefined, _Progress) ->
    ok;
updateProgressDialog(PDlg, Progress) ->
    wxProgressDialog:update(PDlg, Progress).

waitForTables(_TablesToCreate, _PDlg, 30) ->
    ok;
waitForTables(TablesToCreate, PDlg, Prog) ->
    updateProgressDialog(PDlg, Prog),
    case mnesia:wait_for_tables(TablesToCreate, 1000) of
        ok ->
            ok;
        _ ->
            waitForTables(TablesToCreate, PDlg, Prog + 1)
    end.

migratePeerLastSeen() ->
    mnesia:transaction(
      fun() ->
              mnesia:foldl(
                fun(#conCfg{userName = User, updateTime = UpdateTime}, ok)
                      when UpdateTime =/= undefined,
                           UpdateTime =/= configured ->
                        case mnesia:read(peerSeen, User, write) of
                            [] ->
                                eTodoVault:write(#peerSeen{userName = User,
                                                       lastSeen = UpdateTime});
                            _ ->
                                ok
                        end,
                        ok;
                   (_, ok) ->
                        ok
                end,
                ok,
                conCfg)
      end).

removeStaleConnectionRecords(Cutoff, ProtectedUsers) ->
    Protected = sets:from_list(ProtectedUsers),
    Connections = mnesia:match_object(conCfg, #conCfg{_ = '_'}, write),
    lists:foldl(
      fun(#conCfg{userName = User, updateTime = UpdateTime}, Removed) ->
              case UpdateTime =:= configured orelse sets:is_element(User, Protected) of
                  true ->
                      Removed;
                  false ->
                      SeenTime = case mnesia:read(peerSeen, User, read) of
                                     [#peerSeen{lastSeen = LastSeen}] -> LastSeen;
                                     [] -> UpdateTime
                                 end,
                      case datetime_before(SeenTime, Cutoff) of
                          true ->
                              mnesia:delete({conCfg, User}),
                              mnesia:delete({peerSeen, User}),
                              [User | Removed];
                          false ->
                              Removed
                      end
              end
      end,
      [],
      Connections).

datetime_before({{_, _, _}, {_, _, _}} = DateTime,
                {{_, _, _}, {_, _, _}} = Cutoff) ->
    calendar:datetime_to_gregorian_seconds(DateTime) <
        calendar:datetime_to_gregorian_seconds(Cutoff);
datetime_before(_, _) ->
    false.


createTables(_Existing, []) ->
    ok;
createTables(Existing, [Table|Rest]) ->
    Result = createTable(lists:member(Table, Existing), Table),
    eLog:log(debug, ?MODULE, createTables, [Table, Result],
             "Creating table.", ?LINE),
    createTables(Existing, Rest).

createTable(_, schema) ->
    mnesia:stop(),
    mnesia:create_schema([node()]),
    mnesia:start();

createTable(false, alarmCfg) ->
    mnesia:create_table(alarmCfg, [{attributes, recordInfo(alarmCfg)},
                                   {disc_copies, [node()]},
                                   {index, [userName]}, {type, bag}]);
createTable(false, userInfo) ->
    mnesia:create_table(userInfo, [{attributes, recordInfo(userInfo)},
                                   {disc_copies, [node()]},
                                   {index, [uid, parent]}, {type, bag}]);
createTable(false, logWork) ->
    mnesia:create_table(logWork, [{attributes, recordInfo(logWork)},
                                  {disc_copies, [node()]},
                                  {index, [uid, date]},
                                  {type, bag}]);
createTable(false, httpd_user) ->
    mnesia:create_table(httpd_user, [{type, bag}, {disc_copies, [node()]},
                                     {attributes, recordInfo(httpd_user)}]);
createTable(false, httpd_group) ->
    mnesia:create_table(httpd_group, [{type, bag}, {disc_copies, [node()]},
                                      {attributes, recordInfo(httpd_group)}]);
createTable(false, Table) ->
    mnesia:create_table(Table, [{attributes, recordInfo(Table)},
                                {disc_copies, [node()]}]);
createTable(true, Table) ->
    OldAtt  = mnesia:table_info(Table, attributes),
    NewAtt  = recordInfo(Table),
    DiffAtt = NewAtt -- OldAtt,
    case OldAtt of
        NewAtt ->
            %% No change
            ok;
        _ ->
            case DiffAtt of
                [] ->
                    %% Columns deleted
                    deleteColumns(Table, length(NewAtt) + 1);
                _ ->
                    %% Columns added
                    Columns = columns(DiffAtt),
                    appendColumns(Table, Columns)
            end
    end.

columns(Columns) ->
    columns(Columns, []).

columns([], Values) ->
    lists:reverse(Values);
columns([Column|Rest], Values) ->
    columns(Rest, [value(Column)|Values]).

value(showLogin)       -> false;
value(emailReminder)   -> false;
value(filter)          -> [];
value(splitterMain)    -> 85;
value(splitterComment) -> 250;
value(splitterMsg)     -> 100;
value(splitHorizMsg)   -> 500;
value(splitHorizOff)   -> 500;
value(notifOrder)      -> 0;
value(numOfNotifEmail) -> 5;
value(_Column)         -> undefined.

getLists(User) ->
    Result = match(#userInfo{userName = User, _ = '_'}),
    getLists2(Result, []).

getLists2([], Lists) ->
    Lists;
getLists2([#userInfo{parent = Parent}|Rest], Lists) ->
    getLists2(Rest, lists:umerge([Parent], Lists)).

%% Web passwords saved in plain text by older versions are hashed.
protectWebPasswords() ->
    [protectWebPassword(UserCfg) || UserCfg <- match(#userCfg{_ = '_'})],
    ok.

protectWebPassword(UserCfg = #userCfg{userName = User, webPassword = Pwd}) ->
    case protectUserCfg(UserCfg) of
        #userCfg{webPassword = Pwd} ->
            ok;
        UserCfg2 ->
            logger:notice("eTodo: hashed the plain text web password "
                          "of ~ts", [User]),
            mnesia:transaction(fun() -> eTodoVault:write(UserCfg2) end)
    end.

protectUserCfg(UserCfg = #userCfg{webPassword = Pwd}) ->
    UserCfg#userCfg{webPassword = eTodoPassword:protect(Pwd)}.

checkAndRepair() ->
    Res   = match(#conCfg{_ = '_'}),
    Users = [User || #conCfg{userName = User} <- Res],
    checkAndRepair(Users).

checkAndRepair([]) ->
    ok;
checkAndRepair([User|Rest]) ->
    Lists = getLists(User),
    checkAndRepair(User, Lists),
    checkAndRepair(Rest).

checkAndRepair(_User, []) ->
    ok;
checkAndRepair(User, [List|Lists]) ->
    Result  = match(#userInfo{userName = User,
                              parent   = List,
                              _        = '_'}),
    Result2 = lists:keysort(#userInfo.row, Result),
    checkAndRepair(User, Result2, 0),
    checkAndRepair(User, Lists).

checkAndRepair(_User, [], _Row) ->
    ok;
checkAndRepair(User, [#userInfo{row = Row}|Rest], Row) ->
    checkAndRepair(User, Rest, Row + 1);
checkAndRepair(User, [UserInfo|Rest], Row) ->
    case matchOne(UserInfo#userInfo{row = '_'}) of
        #userInfo{} ->
            %% Table has user info but with wrong row.
            UserInfo2 = UserInfo#userInfo{row = Row},
            eLog:log(debug, ?MODULE, checkAndRepair, [UserInfo, UserInfo2],
                     "Repairing table.", ?LINE),
            mnesia:transaction(
              fun() ->
                      delete_object(UserInfo),
                      eTodoVault:write(UserInfo2)
              end);
        undefined ->
            %% Table has duplicates of same uid in same list.
            mnesia:transaction(
              fun() ->
                      delete_object(UserInfo)
              end)
    end,
    checkAndRepair(User, Rest, Row + 1).


%%--------------------------------------------------------------------
%% @private
%% @doc
%% Handling call messages
%%
%% @spec handle_call(Request, From, State) ->
%%                                   {reply, Reply, State} |
%%                                   {reply, Reply, State, Timeout} |
%%                                   {noreply, State} |
%%                                   {noreply, State, Timeout} |
%%                                   {stop, Reason, Reply, State} |
%%                                   {stop, Reason, State}
%% @end
%%--------------------------------------------------------------------
handle_call({vault_call, Context, Request}, From,
            State = #state{vaultKeys = Keys}) ->
    Now = erlang:monotonic_time(second),
    LiveKeys = maps:filter(fun(_, {_, Until}) -> Until > Now end, Keys),
    Access = maps:from_list([{Id, Key} ||
                              {{Session, Id}, {Key, _}} <- maps:to_list(LiveKeys),
                              Session =:= Context]),
    put(etodo_vault_access, Access),
    put(etodo_vault_request_context, Context),
    try
        {atomic, ok} = mnesia:transaction(fun() -> guardVaultRequest(Request) end),
        handle_call(Request, From, State#state{vaultKeys = LiveKeys})
    catch
        throw:{aborted, Reason} ->
            {reply, {error, {vault, Reason}}, State#state{vaultKeys = LiveKeys}};
        error:{badmatch, {aborted, Reason}} ->
            {reply, {error, {vault, Reason}}, State#state{vaultKeys = LiveKeys}}
    after
        erase(etodo_vault_access),
        erase(etodo_vault_request_context)
    end;
handle_call({vaultInfo, User, List}, _From, State) ->
    Reply = case read(vault, {User, List}) of
                undefined -> unprotected;
                Vault -> {protected, Vault}
            end,
    {reply, Reply, State};
handle_call({vaultUnlocked, User, List}, _From, State) ->
    Access = get(etodo_vault_access),
    Reply = read(vault, {User, List}) =:= undefined orelse
            maps:is_key({User, List}, Access),
    {reply, Reply, State};
handle_call({protectList, Vault = #vault{id = {User, List} = Id}, Key},
            _From, State) ->
    Cfg = read(userCfg, User),
    Valid = case Cfg of
                #userCfg{lists = Lists} when is_list(Lists) ->
                    lists:member(List, Lists) andalso List =/= ?defTaskList
                        andalso List =/= ?defInbox;
                _ -> false
            end,
    Result = case Valid of
                 true -> mnesia:transaction(fun() -> eTodoVault:protect(Vault, Key) end);
                 false -> {aborted, invalid_list}
             end,
    case Result of
        {atomic, ok} ->
            {reply, ok, grantVault(Id, Key, State)};
        {aborted, Reason} -> {reply, {error, Reason}, State}
    end;
handle_call({unlockList, Vault = #vault{id = Id}, Key}, _From, State) ->
    case read(vault, Id) of
        Vault -> {reply, ok, grantVault(Id, Key, State)};
        _ -> {reply, {error, vault_changed}, State}
    end;
handle_call({unprotectList, Id}, _From, State) ->
    case mnesia:transaction(fun() -> eTodoVault:unprotect(Id) end) of
        {atomic, ok} ->
            Keys = maps:filter(fun({_, V}, _) -> V =/= Id end,
                               State#state.vaultKeys),
            {reply, ok, State#state{vaultKeys = Keys, undo = [], redo = []}};
        {aborted, Reason} -> {reply, {error, Reason}, State}
    end;
handle_call(lockVaults, _From, State) ->
    Context = get(etodo_vault_request_context),
    Keys = maps:filter(fun({Session, _}, _) -> Session =/= Context end,
                       State#state.vaultKeys),
    {reply, ok, State#state{vaultKeys = Keys, undo = [], redo = []}};
handle_call({restoreBackup, Path}, From, State) ->
    case eTodoRestore:restore(Path, databaseTables()) of
        ok -> handle_call(revokeVaults, From, State);
        {error, _} = Error -> {reply, Error, State}
    end;
handle_call(revokeVaults, _From, State) ->
    eTodoPush:broadcast(<<"vaults">>),
    {reply, ok, State#state{vaultKeys = #{}, undo = [], redo = []}};
handle_call(vaultLifetime, _From, State = #state{vaultKeys = Keys}) ->
    Context = get(etodo_vault_request_context),
    Remaining = [Until - erlang:monotonic_time(second) ||
                    {{Session, _}, {_, Until}} <- maps:to_list(Keys),
                    Session =:= Context],
    Lifetime = case Remaining of [] -> 0; _ -> max(0, lists:min(Remaining)) end,
    {reply, Lifetime, State};
handle_call({vaultLifetime, Id}, _From, State = #state{vaultKeys = Keys}) ->
    Remaining = case maps:find({get(etodo_vault_request_context), Id}, Keys) of
                    {ok, {_, Until}} -> max(0, Until - erlang:monotonic_time(second));
                    error -> 0
                end,
    {reply, Remaining, State};
handle_call({isProtected, Uid}, _From, State) ->
    {atomic, Reply} = mnesia:transaction(fun() -> eTodoVault:protected(Uid) end),
    {reply, Reply, State};
handle_call({taskVaultList, User, Uid}, _From, State) ->
    {atomic, Reply} = mnesia:transaction(fun() ->
        case eTodoVault:task_vault(Uid) of
            {User, List} -> {ok, List};
            _ -> undefined
        end
    end),
    {reply, Reply, State};
handle_call({getSecret, Uid}, _From, State) ->
    case read(todo, Uid) of
        #todo{} ->
            Reply = case read(taskSecret, Uid) of
                        #taskSecret{value = Value} -> {ok, Value};
                        undefined -> {ok, <<>>}
                    end,
            {reply, Reply, State};
        _ -> {reply, {error, vault_locked}, State}
    end;
handle_call({saveSecret, Uid, Value}, _From, State) ->
    Result = mnesia:transaction(fun() ->
        case eTodoVault:task_vault(Uid) of
            undefined -> mnesia:abort(secret_requires_protected_task);
            _ ->
                eTodoVault:key(eTodoVault:task_vault(Uid)),
                case eTodoVault:read(todo, Uid) of
                    [] -> mnesia:abort(task_not_found);
                    [_] -> ok
                end,
                case Value of
                    <<>> ->
                        [eTodoVault:delete(R) ||
                            R <- eTodoVault:read(taskSecret, Uid)];
                    _ -> eTodoVault:write(#taskSecret{uid = Uid, value = Value})
                end,
                ok
        end
    end),
    Reply = case Result of
                {atomic, ok} -> ok;
                {aborted, Reason} -> {error, Reason}
            end,
    {reply, Reply, State#state{undo = [], redo = []}};
handle_call({updateConnection, #conCfg{userName = ""}}, _From, State) ->
    {reply, ok, State};
handle_call({updateConnection, #conCfg{userName = undefined}}, _From, State) ->
    {reply, ok, State};
handle_call({updateConnection, ConCfg}, _From, State) ->
    Default = #conCfg{updateTime = eTodoUtils:dateTime()},
    OldCfg  = default(read(conCfg, ConCfg#conCfg.userName), Default),
    ConCfg2 = ConCfg#conCfg{email      = default(ConCfg#conCfg.email,
                                                 OldCfg#conCfg.email),
                            host       = default(ConCfg#conCfg.host,
                                                 OldCfg#conCfg.host),
                            port       = default(ConCfg#conCfg.port,
                                                 OldCfg#conCfg.port),
                            updateTime = default(ConCfg#conCfg.updateTime,
                                                 OldCfg#conCfg.updateTime)},
    Result = mnesia:transaction(fun() -> eTodoVault:write(ConCfg2) end),
    {reply, Result, State};
handle_call({removeConnection, #conCfg{userName = UserName}}, _From, State) ->
    Result = mnesia:transaction(
               fun() ->
                       mnesia:delete({conCfg, UserName}),
                       mnesia:delete({peerSeen, UserName})
               end),
    {reply, Result, State};
handle_call({updatePeerLastSeen, User, LastSeen}, _From, State) ->
    Result = mnesia:transaction(
               fun() ->
                       eTodoVault:write(#peerSeen{userName = User,
                                              lastSeen = LastSeen})
               end),
    {reply, Result, State};
handle_call({removeStaleConnections, Cutoff, ProtectedUsers}, _From, State) ->
    Result = mnesia:transaction(
               fun() ->
                       removeStaleConnectionRecords(Cutoff, ProtectedUsers)
               end),
    {reply, Result, State};
handle_call(Event = {addReminder, Reminder}, _From, State) ->
    {Result, Object} = doAddReminder(Reminder),
    State2 = addToUndo({Event, {delReminder, Object}}, State),
    {reply, Result, State2};
handle_call(Event = {addTodo, UserInfo, Todo}, _From, State) ->
    Result = writeTodo(UserInfo, Todo),
    State2 = addToUndo({Event, {delTodo, UserInfo#userInfo.uid}}, State),
    {reply, Result, State2};
handle_call(Event = {assignLists, User, Uid, Lists}, _From, State) ->
    {Result, UndoInfo} = doAssignLists(User, Uid, Lists),
    State2 = addToUndo({Event, {undoAssignLists, User, Uid, UndoInfo}}, State),
    {reply, Result, State2};
handle_call({addVaultTodo, Info = #userInfo{userName = User, parent = List},
             Todo = #todo{uid = Uid}, Estimate, Remaining, Secret}, _From, State) ->
    {atomic, ok} = mnesia:transaction(fun() ->
        eTodoVault:key({User, List}),
        insertRow(Info),
        case writeTodo(Info, Todo) of
            {atomic, ok} -> ok;
            {aborted, Reason} -> mnesia:abort(Reason)
        end,
        case eTodoVault:task_vault(Uid) of
            {User, List} -> ok;
            _ -> mnesia:abort(secret_requires_protected_task)
        end,
        eTodoVault:write(#logTime{uid = integer_to_list(Uid),
                                  timeEstimate = Estimate, timeRemaining = Remaining}),
        writeOptionalSecret(Uid, Secret)
    end),
    {reply, ok, State};
handle_call({editTask, User, Original, Private, Todo = #todo{uid = Uid},
             Estimate, Remaining, Lists, Secret}, _From, State) ->
    {atomic, {Result, State2}} = mnesia:transaction(fun() ->
        guardVaultRequest({updateTodo, Todo}),
        case {eTodoVault:read(todo, Uid), eTodoVault:protected(Uid)} of
            {[Original], Private} -> ok;
            _ -> mnesia:abort(task_changed)
        end,
        Assignment = editAssignments(User, Uid, Lists),
        writeOptionalSecret(Uid, Secret),
        eTodoVault:write(Todo),
        eTodoVault:write(#logTime{uid = integer_to_list(Uid),
                                  timeEstimate = Estimate, timeRemaining = Remaining}),
        case eTodoVault:protected(Uid) of
            true when not Private -> {private, State#state{undo = [], redo = []}};
            true -> {private, State};
            false ->
                Diff = calcDiff(Todo, Original),
                Updated = case Diff of
                    #diff{diff = []} -> State;
                    _ -> addToUndo({{updateTodo, Todo},
                                    {updateTodo, calcDiff(Original, Todo)}}, State)
                end,
                case Assignment of
                    unchanged -> {Diff, Updated};
                    {Chosen, Old} ->
                        {Diff, addToUndo({{assignLists, User, Uid, Chosen},
                                          {undoAssignLists, User, Uid, Old}}, Updated)}
                end
        end
    end),
    {reply, Result, State2};
handle_call({delMessages, User, Type}, _From, State) ->
    Messages = match(#messages{userName = User, type = Type, _ = '_'}),
    DelFun   = fun() ->
                       [eTodoVault:delete(Message) || Message <- Messages]
               end,
    Result   = mnesia:transaction(DelFun),
    eTodoPush:messages_changed(User, Type),
    {reply, Result, State};
handle_call({delMessagesFromOrTo, User, FromOrTo}, _From, State) ->
    Result1  = match(#messages{userName = User, type = msgEntry, _ = '_'}),
    Messages = filterMessages(FromOrTo, Result1),
    DelFun   = fun() ->
                       [eTodoVault:delete(Message) || Message <- Messages]
               end,
    Result   = mnesia:transaction(DelFun),
    eTodoPush:messages_changed(User, msgEntry),
    {reply, Result, State};
handle_call({delReminder, Reminder}, _From, State) ->
    Result = mnesia:transaction(fun() -> delete_object(Reminder) end),
    {reply, Result, State};
handle_call(Event = {delTodo, Uid}, _From, State) ->
    {Result, UndoInfo} = deleteTodo(Uid),
    State2 = addToUndo({Event, {undoDelTodo, UndoInfo}}, State),
    {reply, Result, State2};
handle_call(Event = {delTodo, Uid, Parent}, _From, State) ->
    {Result, UndoInfo} = deleteTodo(Uid, Parent, true),
    State2 = addToUndo({Event, {undoDelTodo, UndoInfo}}, State),
    {reply, Result, State2};
handle_call(Event = {delTodo, Uid, Parent, RemoveAll}, _From, State) ->
    {Result, UndoInfo} = deleteTodo(Uid, Parent, RemoveAll),
    State2 = addToUndo({Event, {undoDelTodo, UndoInfo}}, State),
    {reply, Result, State2};
handle_call(getAllTodos, _From, State) ->
    {reply, publicTodos(), State};
handle_call(getAllUserInfos, _From, State) ->
    Result = match(#userInfo{_ = '_'}),
    {reply, Result, State};
handle_call(getConnections, _From, State) ->
    Result  = match(#conCfg{_ = '_'}),

    SortFun = fun(#conCfg{updateTime = U1}, #conCfg{updateTime = U2}) ->
                      case {U1, U2} of
                          {configured, _} -> true;
                          {_, configured} -> false;
                          _               -> U1 > U2
                      end
              end,
    FilterFun =
        fun (#conCfg{host = undefined}) -> false;
            (#conCfg{port = undefined}) -> false;
            (#conCfg{})                 -> true
        end,
    Result2 = lists:filter(FilterFun, Result),
    Result3 = lists:sort(SortFun, Result2),
    {reply, Result3, State};
handle_call({getConnection, User}, _From, State) ->
    Result = read(conCfg, User),
    {reply, Result, State};
handle_call({getColumns, User}, _From, State) ->
    Result  = getColumns(User, ?Columns),
    {reply, Result, State};
handle_call({countTodos, User, Parent}, _From, State) ->
    Result = match(#userInfo{userName = User, parent = Parent, _ = '_'}),
    {reply, length(Result), State};
handle_call({getETodos, User, Parent, Filter, SearchText, Cfg}, From, State) ->
    handle_call({getETodos, User, Parent, Filter, SearchText, Cfg, undefined},
                From, State);
handle_call({getETodos, User, Parent, Filter, SearchText, Cfg, Keep},
            _From, State) ->
    Cols    = getColumns(User, ?Columns),
    Result  = match(#userInfo{userName = User,
                              parent   = Parent,
                              _        = '_'}),
    Result2 = lists:keysort(#userInfo.row, Result),
    Result3 =
        case lists:member(?assigned, Filter) of
            true ->
                Fun = fun(UserInfo) ->
                              case matchOne(UserInfo#userInfo{parent = '_',
                                                              row    = '_'}) of
                                  undefined ->
                                      false;
                                  _ ->
                                      true
                              end
                      end,
                lists:filter(Fun, Result2);
            false ->
                Result2
        end,
    Result4 = [E || #userInfo{uid = Uid} <- Result3,
                    E <- [makeETodo(Uid, User, Cols)], E =/= undefined],
    Kept    = [ETodo || ETodo = #etodo{uidDB = KUid} <- Result4, KUid =:= Keep],
    Result5 = lists:filter(fun(ETodo) ->
                                   filter(ETodo, Filter)
                                       andalso search(ETodo, SearchText, Cfg)
                           end, Result4),
    Result6 = keep(Kept, Result4, advSearch(User, SearchText, Result5)),
    Result7 = sort(User, Result6),
    {reply, Result7, State};
handle_call({getLists, User, Uid}, _From, State) ->
    Lists = doGetLists(User, Uid),
    {reply, Lists, State};
handle_call({getLoggedWork, User, Uid, Date}, _From, State) ->
    LoggedWork = matchOne(#logWork{userName = User, uid = Uid,
                                   date     = Date,   _ = '_'}),

    Result = case LoggedWork of
                 undefined ->
                     {Date, 0, 0};
                 _ ->
                     {LoggedWork#logWork.date,
                      default(LoggedWork#logWork.hours, 0),
                      default(LoggedWork#logWork.minutes, 0)}
             end,
    {reply, Result, State};
handle_call({getAllLoggedWork, Uid}, _From, State) ->
    LoggedWork = match(#logWork{uid = Uid, _ = '_'}),
    Result     = tot(LoggedWork),
    {reply, Result, State};
handle_call({getAllLoggedWorkInt, Uid}, _From, State) ->
    LoggedWork = match(#logWork{uid = Uid, _ = '_'}),
    Result     = totInt(LoggedWork),
    {reply, Result, State};
handle_call({getAllLoggedWorkDate, Uid}, _From, State) ->
    LoggedWork = match(#logWork{uid = Uid, _ = '_'}),
    DateSorted = lists:keysort(#logWork.date, LoggedWork),
    Result = [toStr({Work#logWork.date,
                     {Work#logWork.hours,
                      Work#logWork.minutes}}) || Work <- DateSorted,
                                                 (Work#logWork.hours + Work#logWork.minutes) =/= 0],
    {reply, Result, State};
handle_call({getWorkDesc, Uid}, _From, State) ->
    Result = default(read(workDesc, Uid), #workDesc{}),
    {reply, Result#workDesc.shortDesc, State};
handle_call({getWorkDescAll, Uid}, _From, State) ->
    Result = default(read(workDesc, Uid), #workDesc{}),
    #workDesc{showInWorkLog = ShowInWorkLog,
              showInTimeLog = ShowInTimeLog,
              shortDesc     = ShortDescription} = Result,
    {reply, {ok, ShortDescription, ShowInWorkLog, ShowInTimeLog}, State};
handle_call({getTime, Uid}, _From, State) ->
    Result = default(read(logTime, Uid), #logTime{}),
    {reply, {default(Result#logTime.timeEstimate, 0),
             default(Result#logTime.timeRemaining, 0)}, State};
handle_call({getMessages, User}, _From, State) ->
    Result1 = match(#messages{userName = User, _ = '_'}),
    Result2 = lists:keysort(#messages.timestamp, Result1),
    Result3 = [zlib:unzip(Msg#messages.message) || Msg <- Result2],
    Result4 = unicode:characters_to_list(Result3),
    {reply, Result4, State};
handle_call({getMessages, User, Types}, _From, State) ->
    Result1 = match(#messages{userName = User, _ = '_'}),
    Result2 = lists:keysort(#messages.timestamp, Result1),
    Result3 = filterMessagesWithType(Types, Result2),
    Result4 = [zlib:unzip(Msg#messages.message) || Msg <- Result3],
    Result5 = unicode:characters_to_list(Result4),
    {reply, Result5, State};
handle_call({getMessagesFromOrTo, User, FromOrTo}, _From, State) ->
    Result1 = match(#messages{userName = User, type = msgEntry, _ = '_'}),
    Result2 = lists:keysort(#messages.timestamp, Result1),
    Result3 = filterMessages(FromOrTo, Result2),
    Result4 = [zlib:unzip(Msg#messages.message) || Msg <- Result3],
    Result5 = unicode:characters_to_list(Result4),
    {reply, Result5, State};
handle_call({getMessageList, User, Types, FromOrTo}, _From, State) ->
    Result1 = match(#messages{userName = User, _ = '_'}),
    Result2 = lists:keysort(#messages.timestamp, Result1),
    Result3 = filterMessagesWithType(Types, Result2),
    Result4 = case FromOrTo of
                  all   -> Result3;
                  Peers -> filterMessages(Peers, Result3)
              end,
    Result5 = [{TS, Type, From, To, zlib:unzip(Msg)}
               || #messages{timestamp = TS, type = Type, from = From,
                            to = To, message = Msg} <- Result4],
    {reply, Result5, State};
handle_call({getMessageSummary, User, Since}, _From, State) ->
    Summarize = fun(#messages{type = Type, timestamp = {Mega, Sec, Micro}},
                    Acc) ->
                        Ms = (Mega * 1000000 + Sec) * 1000 + Micro div 1000,
                        {Latest, New} = maps:get(Type, Acc, {0, 0}),
                        Newer = case Ms > Since of
                                    true  -> 1;
                                    false -> 0
                                end,
                        Acc#{Type => {max(Latest, Ms), New + Newer}};
                   (_Other, Acc) ->
                        Acc
                end,
    Summary = lists:foldl(Summarize, #{},
                          match(#messages{userName = User, _ = '_'})),
    {reply, Summary, State};
handle_call({saveWorkDesc, Uid, WorkDesc, ShowInWorkLog, ShowInTimeLog},
            _From, State) ->
    TS = fun() ->
                 eTodoVault:write(#workDesc{uid           = Uid,
                                        shortDesc     = WorkDesc,
                                        showInTimeLog = ShowInTimeLog,
                                        showInWorkLog = ShowInWorkLog})
         end,
    Result = mnesia:transaction(TS),
    {reply, Result, State};
handle_call({saveTime, Uid, Estimate, Remaining}, _From, State) ->
    TS = fun() ->
                 eTodoVault:write(#logTime{uid           = Uid,
                                       timeEstimate  = Estimate,
                                       timeRemaining = Remaining})
         end,
    Result = mnesia:transaction(TS),
    {reply, Result, State};
handle_call({getLoggedWork, User, Date}, _From, State) ->
    LoggedWork = match(#logWork{userName = User, date = Date, _ = '_'}),
    ShowInWL   = match(#workDesc{showInWorkLog = true, _ = '_'}),
    AddToWL    = addToLoggedWork(LoggedWork, ShowInWL),
    Result = [{LW#logWork.uid, LW#logWork.hours, LW#logWork.minutes} ||
                 LW <- AddToWL, showInWorkLog(LW)],
    {reply, Result, State};
handle_call({logWork, User, Uid, Date, Hours, Minutes}, _From, State) ->
    LoggedWork = #logWork{userName = User,
                          uid      = Uid,
                          date     = Date,
                          hours    = Hours,
                          minutes  = Minutes},
    Result = logWorkToDB(LoggedWork),
    {reply, Result, State};
handle_call({getReminder, User, Uid}, _From, State) ->
    Reminder = matchOne(#alarmCfg{userName = User, uid = Uid, _ = '_'}),
    {reply, Reminder, State};
handle_call({getReminders, User}, _From, State) ->
    Reminders = match(#alarmCfg{userName = User, _ = '_'}),
    {reply, Reminders, State};
handle_call({getRow, User, List}, _From, State) ->
    Result = doGetRow(User, List),
    {reply, Result, State};
handle_call({getTodo, Uid}, _From, State) ->
    Result = read(todo, Uid),
    {reply, Result, State};
handle_call({getPeerTodo, Uid}, _From, State) ->
    {atomic, Result} = mnesia:transaction(fun() ->
        case eTodoVault:protected(Uid) of
            true -> undefined;
            false ->
                case mnesia:read(todo, Uid) of
                    [Todo] -> Todo;
                    [] -> undefined
                end
        end
    end),
    {reply, Result, State};
handle_call({peerWrite, User, Update, Mode}, _From, State) ->
    case mnesia:transaction(fun() -> writePeerTodo(User, Update, Mode) end) of
        {atomic, {changed, Result, Undo}} -> {reply, Result, addToUndo(Undo, State)};
        {atomic, Result} -> {reply, Result, State};
        {aborted, _} -> {reply, ignored, State}
    end;
handle_call({getTodos, User, Parent}, _From, State) ->
    Result  = match(#userInfo{userName = User,
                              parent   = Parent,
                              _        = '_'}),
    Result2 = lists:keysort(#userInfo.row, Result),
    Result3 = [T || #userInfo{uid = Uid} <- Result2,
                    T <- [read(todo, Uid)], T =/= undefined],
    {reply, Result3, State};
handle_call({getTodosSharedWith, User1, User2}, _From, State) ->
    Result2 = getTodosSharedWith(User1, User2, publicTodos()),
    {reply, Result2, State};
handle_call(getUsers, _From, State) ->
    Result1 = match(#conCfg{_ = '_'}),
    Result2 = [User || #conCfg{userName = User} <- Result1],
    {reply, Result2, State};
handle_call({getSubTodos, Uid}, _From, State) ->
    Result1 = match(#userInfo{parent = Uid, _ = '_'}),
    Result2 = [UserInfo#userInfo.uid || UserInfo <- Result1],
    {reply, Result2, State};
handle_call({hasSubTodo, Uid}, _From, State) ->
    Result1 = match(#userInfo{parent = Uid, _ = '_'}),
    Result2 = (Result1 =/= []),
    {reply, Result2, State};
handle_call(Event = {insertTodo, UserInfo, Todo}, _From, State) ->
    Todo2  = Todo#todo{createTime = {date(), time()}},
    Result = mnesia:transaction(fun() ->
        insertRow(UserInfo),
        case writeTodo(UserInfo, Todo2) of
            {atomic, ok} -> ok;
            {aborted, Reason} -> mnesia:abort(Reason)
        end
    end),
    State2  = addToUndo({Event, {delTodo, UserInfo#userInfo.uid}}, State),
    {reply, Result, State2};
handle_call(Event = {moveDown, User, Parent, Uid1, Uid2}, _From, State) ->
    Result  = swapRows(User, Parent, Uid1, Uid2),
    State2  = addToUndo({Event, {moveUp, User, Parent, Uid2, Uid1}}, State),
    {reply, Result, State2};
handle_call(Event = {moveUp, User, Parent, Uid1, Uid2}, _From, State) ->
    Result = swapRows(User, Parent, Uid1, Uid2),
    State2  = addToUndo({Event, {moveDown, User, Parent, Uid2, Uid1}}, State),
    {reply, Result, State2};
handle_call(Event = {moveTo, User, Parent, Uid, BeforeUid}, _From, State) ->
    reorderWithUndo(Event, User, Parent, {move, Uid, BeforeUid}, State);
handle_call(Event = {setTodoOrder, User, Parent, Order}, _From, State) ->
    reorderWithUndo(Event, User, Parent, {restore, Order}, State);
handle_call({readListCfg, UserName, ColumnName, Field}, _From, State) ->
    Config = readConfig(listCfg, UserName, ColumnName),
    Result = getField(listCfg, Field, Config),
    {reply, Result, State};
handle_call({readListCfg, UserName, Field}, _From, State) ->
    Config = readConfig(listCfg, UserName, Field),
    Result = getField(listCfg, Field, Config),
    {reply, Result, State};
handle_call({readUserCfg, UserName}, _From, State) ->
    Config = default(read(userCfg, UserName), #userCfg{userName = UserName}),
    {reply, Config, State};
handle_call({moveTodosToTaskList, User, List, Lists}, _From, State) ->
    Result = doMoveTodosToTaskList(User, List, Lists),
    {reply, Result, State};
handle_call(redo, _From, State = #state{redo = []}) ->
    {reply, empty, State};
handle_call(redo, _From, State = #state{redo = [RedoInfo|Rest],
                                        undo = UndoList}) ->
    {Event, _UndoInfo} = RedoInfo,
    eLog:log(debug, ?MODULE, redo, [Event, Rest, UndoList],
             "Undo executed.", ?LINE),
    handle_call(Event, redo,
                State#state{undo   = [RedoInfo|UndoList],
                            redo   = Rest,
                            opType = redo});
handle_call(Event = {saveListCfg, UserName, Field, Value}, _From, State) ->
    Config1 = readConfig(listCfg, UserName, Field),
    Config2 = Config1#listCfg{key = {UserName, Field}, userName = UserName},
    Config3 = setField(listCfg, Field, Value, Config2),
    Result  = mnesia:transaction(fun() -> eTodoVault:write(Config3) end),
    State2  = addToUndo({Event, {undoSaveCfg, Config1}}, State),
    {reply, Result, State2};
handle_call(Event = {saveListCfg, UserName, Column, Field, Value},
            _From, State) ->
    Config1 = readConfig(listCfg, UserName, Column),
    Config2 = Config1#listCfg{key = {UserName, Column},
                              userName = UserName, columnName = Column},
    Config3 = setField(listCfg, Field, Value, Config2),
    Result  = mnesia:transaction(fun() -> eTodoVault:write(Config3) end),
    State2  = addToUndo({Event, {undoSaveCfg, Config1}}, State),
    {reply, Result, State2};
handle_call({saveUserCfg, UserCfg}, _From, State) ->
    UserCfg2 = protectUserCfg(UserCfg),
    Result   = mnesia:transaction(fun() -> eTodoVault:write(UserCfg2) end),
    {reply, Result, State};
handle_call(Event = {updateTodo, UserInfo = #userInfo{}}, _From, State) ->
    Object = matchOne(UserInfo#userInfo{row = '_'}),
    Result = mnesia:transaction(
               fun() ->
                       delete_object(Object),
                       eTodoVault:write(UserInfo)
               end),
    State2  = addToUndo({Event, {updateTodo, Object}}, State),
    {reply, Result, State2};
handle_call(Event = {updateTodo, Todo = #todo{}}, _From, State) ->
    Object = read(todo, Todo#todo.uid),
    Result = calcDiff(Todo, Object),
    case Result of
        #diff{diff = []} ->
            {reply, Result, State};
        Result ->
            Diff = calcDiff(Object, Todo),
            {atomic, ok} = mnesia:transaction(fun() ->
                                       eTodoVault:write(Todo)
                               end),
            State2  = addToUndo({Event, {updateTodo, Diff}}, State),
            {reply, Result, State2}
    end;
handle_call(Event = {updateTodo, Todo = #diff{}}, _From, State) ->
    Object = read(todo, Todo#diff.uid),
    Todo2  = applyDiff(Todo, Object),

    Result = mnesia:transaction(fun() ->
                                        eTodoVault:write(Todo2)
                                end),
    State2  = addToUndo({Event, {updateTodo, calcDiff(Object, Todo2)}}, State),
    {reply, Result, State2};
handle_call(clearUndo, _From, State) ->
    {reply, ok, State#state{undo = [], redo = []}};
handle_call(undo, _From, State = #state{undo = []}) ->
    {reply, empty, State};
handle_call(undo, From, State = #state{redo = RedoList,
                                       undo = [UndoInfo|Rest]}) ->
    {_RedoInfo, Event} = UndoInfo,
    eLog:log(debug, ?MODULE, undo, [Event, Rest, RedoList],
             "Undo executed.", ?LINE),
    handle_call(Event, From,
                State#state{undo   = Rest,
                            redo   = [UndoInfo|RedoList],
                            opType = undo});
handle_call(undoStatus, _From, State = #state{undo = L1, redo = L2}) ->
    {reply, {L1 =/= [], L2 =/= []}, State};
handle_call({undoDelTodo, UndoInfo}, _From, State) ->
    Reply = undoDelTodo(UndoInfo),
    {reply, Reply, State};
handle_call({restoreTodoOrder, User, Parent, Order}, _From, State) ->
    Result = reorderTodo(User, Parent, {restore, Order}),
    State2 = case State of
                 #state{opType = undo} -> State#state{opType = normal};
                 #state{opType = redo} -> State#state{opType = normal};
                 _ -> State
             end,
    case Result of
        {atomic, {ok, _OldOrder, _Changed}} ->
            {reply, {atomic, ok}, State2};
        Error ->
            {reply, Error, State2}
    end;
handle_call({undoAssignLists, User, Uid, UndoInfo}, _From, State) ->
    Reply = undoAssignLists(User, Uid, UndoInfo),
    {reply, Reply, State};
handle_call({undoSaveCfg, Config}, _From, State) ->
    Result  = mnesia:transaction(fun() -> eTodoVault:write(Config) end),
    {reply, Result, State};
handle_call(_Request, _From, State) ->
    Reply = ok,
    {reply, Reply, State}.

%%--------------------------------------------------------------------
%% @private
%% @doc
%% Handling cast messages
%%
%% @spec handle_cast(Msg, State) -> {noreply, State} |
%%                                  {noreply, State, Timeout} |
%%                                  {stop, Reason, State}
%% @end
%%--------------------------------------------------------------------
handle_cast({appendToPage, User, Type, From, To, Html}, State) ->
    HtmlUtf8 = unicode:characters_to_binary(Html, utf8),
    TS = fun() ->
                 eTodoVault:write(#messages{key       = make_ref(),
                                        timestamp = erlang:timestamp(),
                                        userName  = User,
                                        type      = Type,
                                        from      = From,
                                        to        = To,
                                        message   = zlib:zip(HtmlUtf8)})
         end,
    mnesia:transaction(TS),
    eTodoPush:messages_changed(User, Type),
    {noreply, State};
handle_cast(stop, State) ->
    {stop, normal, State};
handle_cast(_Msg, State) ->
    {noreply, State}.

%%--------------------------------------------------------------------
%% @private
%% @doc
%% Handling all non call/cast messages
%%
%% @spec handle_info(Info, State) -> {noreply, State} |
%%                                   {noreply, State, Timeout} |
%%                                   {stop, Reason, State}
%% @end
%%--------------------------------------------------------------------
handle_info({mnesia_table_event, {delete_object, #todo{uid = Uid}, _}}, State) ->
    %% Only conversion of existing plaintext needs to clear stale web views.
    %% New protected tasks have no plaintext to remove.
    case mnesia:dirty_read(vaultTask, Uid) of
        [#vaultTask{vaultId = {User, _}}] ->
            eTodoPush:notify(User, <<"vaults">>);
        [] -> ok
    end,
    {noreply, State};
handle_info(expireVaults, State = #state{vaultKeys = Keys}) ->
    Now = erlang:monotonic_time(second),
    Live = maps:filter(fun(_, {_, Until}) -> Until > Now end, Keys),
    {noreply, State#state{vaultKeys = Live}};
handle_info(_Info, State) ->
    {noreply, State}.

%%--------------------------------------------------------------------
%% @private
%% @doc
%% This function is called by a gen_server when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any
%% necessary cleaning up. When it returns, the gen_server terminates
%% with Reason. The return value is ignored.
%%
%% @spec terminate(Reason, State) -> void()
%% @end
%%--------------------------------------------------------------------
terminate(_Reason, _State) ->
    ok.

%%--------------------------------------------------------------------
%% @private
%% @doc
%% Convert process state when code is changed
%%
%% @spec code_change(OldVsn, State, Extra) -> {ok, NewState}
%% @end
%%--------------------------------------------------------------------
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%%===================================================================
%%% Internal functions
%%%===================================================================

%%====================================================================
%% ?defInbox is ?defTaskList with a filter.
%%====================================================================
toList(UserInfo = #userInfo{parent = ?defInbox}) ->
    UserInfo#userInfo{parent = ?defTaskList};
toList(?defInbox) -> ?defTaskList;
toList(Other)     -> Other.

%%====================================================================
%% Add reminder to database.
%%====================================================================
doAddReminder(Reminder) ->
    Uid     = Reminder#alarmCfg.uid,
    User    = Reminder#alarmCfg.userName,
    Pattern = #alarmCfg{uid = Uid, userName = User, _ = '_'},
    Object  = matchOne(Pattern),
    Result  =
        mnesia:transaction(
          fun() ->
                  delete_object(Object),
                  eTodoVault:write(Reminder)
          end),
    {Result, Object}.

%%====================================================================
%% Search database for pattern, if we match none or more than on
%% return undefined, otherwise return row that matched.
%%====================================================================
matchOne(Pattern) ->
    case match(Pattern) of
        [Value] ->
            Value;
        _ ->
            undefined
    end.

%%====================================================================
%% Search database for pattern, return all the rows that matched.
%%====================================================================
match(Pattern) ->
    case mnesia:transaction(fun() -> eTodoVault:match(Pattern) end) of
        {atomic, Result} ->
            Result;
        {aborted, Reason} ->
            throw({aborted, Reason})
    end.

%%====================================================================
%% Read a value of a field in a table, if we find it return it
%% otherwise return undefined.
%%====================================================================
read(Table, Key) ->
    Result = mnesia:transaction(fun() -> eTodoVault:read(Table, Key) end),
    case Result of
        {atomic, [Value]} ->
            Value;
        {atomic, _} -> undefined;
        {aborted, Reason} -> throw({aborted, Reason})
    end.

%%====================================================================
%% Log work to database
%%====================================================================
logWorkToDB(LogWork = #logWork{userName = User, uid = Uid, date = Date}) ->
    case matchOne(#logWork{userName = User, uid = Uid, date = Date, _  = '_'}) of
        undefined ->
            mnesia:transaction(
              fun() ->
                      eTodoVault:write(LogWork)
              end);
        OldLoggedWork ->
            mnesia:transaction(
              fun() ->
                      eTodoVault:delete(OldLoggedWork),
                      eTodoVault:write(LogWork)
              end)
    end.

%%====================================================================
%% Write task to database, write both user info and task info in the
%% same transaction.
%%====================================================================
writeOptionalSecret(_, <<>>) -> ok;
writeOptionalSecret(Uid, Secret) ->
    eTodoVault:write(#taskSecret{uid = Uid, value = Secret}).

writeTodo(UserInfo = #userInfo{parent = ?defTaskList}, Todo) ->
    case matchOne(UserInfo#userInfo{parent = ?defTaskList, row = '_'}) of
        undefined ->
            mnesia:transaction(
              fun() ->
                      eTodoVault:write(UserInfo),
                      eTodoVault:write(Todo)
              end);
        OldTodo ->
            mnesia:transaction(fun() ->
                                       delete_object(OldTodo),
                                       eTodoVault:write(UserInfo),
                                       eTodoVault:write(Todo)
                               end)
    end;
writeTodo(UserInfo = #userInfo{userName = User}, Todo) ->
    case matchOne(UserInfo#userInfo{parent = ?defTaskList, row = '_'}) of
        undefined ->
            Row       = doGetRow(User, ?defTaskList),
            UserInfo2 = UserInfo#userInfo{parent = ?defTaskList, row = Row},
            mnesia:transaction(
              fun() ->
                      eTodoVault:write(UserInfo),
                      eTodoVault:write(UserInfo2),
                      eTodoVault:write(Todo)
              end);
        _ ->
            mnesia:transaction(fun() ->
                                       eTodoVault:write(UserInfo),
                                       eTodoVault:write(Todo)
                               end)
    end.

%%====================================================================
%% Delete all database info regarding a task.
%%====================================================================
deleteTodo(Uid, ?defTaskList, true) ->
    deleteTodo(Uid);
deleteTodo(Uid, Parent, _) ->
    Objects1 = match(#userInfo{uid = Uid, _ = '_'}),
    Objects2 = match(#userInfo{uid = Uid, parent = Parent, _ = '_'}),
    case (Objects1 == Objects2) of
        true ->
            U1 = read(todo, Uid),
            {mnesia:transaction(
               fun() ->
                       delete_object(U1),
                       [deleteObject(Object) || Object <- Objects1]
               end),
             {U1, Objects1}};
        false ->
            {mnesia:transaction(
               fun() ->
                       [deleteObject(Object) || Object <- Objects2]
               end),
             Objects2}
    end.

deleteTodo(Uid) ->
    U1      = read(todo, Uid),
    Objects = match(#userInfo{uid = Uid, _ = '_'}),
    {mnesia:transaction(
       fun() ->
               delete_object(U1),
               [deleteObject(Object) || Object <- Objects]
       end),
     {U1, Objects}}.

undoDelTodo({U1, Objects}) ->
    mnesia:transaction(
      fun() ->
              eTodoVault:write(U1),
              [insertObject(Object) || Object <- Objects]
      end).

deleteObject(Object = #userInfo{row      = Row,
                                parent   = Parent,
                                userName = User}) ->
    UserInfos = match(#userInfo{userName = User, parent = Parent, _ = '_'}),
    updateRow(UserInfos, {removed, Row}),
    delete_object(Object).

insertObject(Object = #userInfo{row      = Row,
                                parent   = Parent,
                                userName = User}) ->
    UserInfos = match(#userInfo{userName = User, parent = Parent, _ = '_'}),
    updateRow(UserInfos, {added, Row}),
    eTodoVault:write(Object).

updateRow([], _) ->
    ok;
updateRow([UserInfo|Rest],{added, Index}) ->
    Row = UserInfo#userInfo.row,
    case Index =< Row of
        true ->
            {atomic, ok} = mnesia:transaction(
              fun() ->
                      %% Row-only changes must also work for locked siblings.
                      mnesia:delete_object(UserInfo),
                      mnesia:write(UserInfo#userInfo{row = Row + 1})
              end),
            updateRow(Rest, {added, Index});
        false ->
            updateRow(Rest, {added, Index})
    end;
updateRow([UserInfo|Rest],{removed, Index}) ->
    Row = UserInfo#userInfo.row,
    case Index < Row of
        true ->
            mnesia:transaction(
              fun() ->
                      delete_object(UserInfo),
                      eTodoVault:write(UserInfo#userInfo{row = Row - 1})
              end),
            updateRow(Rest, {removed, Index});
        false ->
            updateRow(Rest, {removed, Index})
    end.

delete_object(undefined) -> ok;
delete_object(Object)    ->
    eTodoVault:delete(Object).

%%====================================================================
%% Insert row at the begining of the list, update row on all following.
%%====================================================================
insertRow(#userInfo{userName = User, parent = Parent, row = Row}) ->
    UserInfos = match(#userInfo{userName = User,
                                parent   = Parent, _ = '_'}),
    updateRow(UserInfos, {added, Row}).

readConfig(Table, UserName, Key) ->
    case {Table, read(Table, {UserName, Key})} of
        {userCfg, undefined} ->
            #userCfg{userName = UserName};
        {listCfg, undefined} ->
            #listCfg{userName = UserName};
        {Table, Config} ->
            Config
    end.

%%====================================================================
%% Get/Set a record field.
%%====================================================================
getField(Field, ETodo) ->
    Fields = record_info(fields, etodo),
    getField(Fields, Field, ETodo, 2).

getField(listCfg, Field, Config) ->
    Fields = record_info(fields, listCfg),
    getField(Fields, Field, Config, 2);
getField(userCfg, Field, Config) ->
    Fields = record_info(fields, userCfg),
    getField(Fields, Field, Config, 2).

getField([], _Field, _Config, _Index)     -> undefined;
getField([Field|_], Field, Config, Index) -> element(Index, Config);
getField([_Field|Rest], Field, Config, Index) ->
    getField(Rest, Field, Config, Index + 1).


setField(userCfg, Field, Value, Config) ->
    Fields = record_info(fields, userCfg),
    setField(Fields, Field, Value, Config, 2);
setField(listCfg, Field, Value, Config) ->
    Fields = record_info(fields, listCfg),
    setField(Fields, Field, Value, Config, 2).

setField([], _Field, _Value, _Config, _Index) ->
    undefined;
setField([Field|_], Field, Value, Config, Index) ->
    setelement(Index, Config, Value);
setField([_Field|Rest], Field, Value, Config, Index) ->
    setField(Rest, Field, Value, Config, Index + 1).

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
getCol(User, Column, Def) ->
    case getField(listCfg, order, readConfig(listCfg, User, Column)) of
        Num when is_integer(Num) ->
            Num;
        _Else ->
            Def
    end.

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
addToUndo(_UndoInfo, State = #state{opType = redo}) ->
    State#state{opType = normal};
addToUndo(_UndoInfo, State = #state{opType = undo}) ->
    State#state{opType = normal};
addToUndo({Event, _} = UndoInfo, State) ->
    case privateUndoEvent(Event) of
        true -> State;
        false -> addPublicToUndo(UndoInfo, State)
    end.

privateUndoEvent({updateTodo, #todo{uid = Uid}}) -> vaultTaskExists(Uid);
privateUndoEvent({updateTodo, #diff{uid = Uid}}) -> vaultTaskExists(Uid);
privateUndoEvent({updateTodo, #userInfo{uid = Uid}}) -> vaultTaskExists(Uid);
privateUndoEvent({addTodo, #userInfo{uid = Uid}, _}) -> vaultTaskExists(Uid);
privateUndoEvent({insertTodo, #userInfo{uid = Uid}, _}) -> vaultTaskExists(Uid);
privateUndoEvent({assignLists, _, Uid, _}) -> vaultTaskExists(Uid);
privateUndoEvent({delTodo, Uid}) -> vaultTaskExists(Uid);
privateUndoEvent({delTodo, Uid, _}) -> vaultTaskExists(Uid);
privateUndoEvent({delTodo, Uid, _, _}) -> vaultTaskExists(Uid);
privateUndoEvent({addReminder, #alarmCfg{uid = Uid}}) -> vaultTaskExists(Uid);
privateUndoEvent(_) -> false.

addPublicToUndo({{updateTodo, _}, {updateTodo, #todo{priority   = undefined,
                                               status     = undefined,
                                               doneTime   = undefined,
                                               dueTime    = undefined,
                                               comment    = undefined,
                                               progress   = undefined,
                                               sharedWith = undefined,
                                               owner      = undefined}}},
          State) ->
    State;
addPublicToUndo(UndoInfo, State = #state{undo = UndoList}) ->
    State#state{undo = [UndoInfo|UndoList]}.

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
swapRows(User, Parent, Uid1, Uid2) ->
    UserInfo1 = matchOne(#userInfo{userName = User,
                                   uid      = Uid1,
                                   parent   = Parent, _ = '_'}),
    UserInfo2 = matchOne(#userInfo{userName = User,
                                   uid      = Uid2,
                                   parent   = Parent, _ = '_'}),

    UserInfoRow1 = UserInfo1#userInfo.row,
    UserInfoRow2 = UserInfo2#userInfo.row,

    NewUserInfo1 = UserInfo1#userInfo{row = UserInfoRow2},
    NewUserInfo2 = UserInfo2#userInfo{row = UserInfoRow1},

    Result = mnesia:transaction(fun() ->
                               delete_object(UserInfo1),
                               delete_object(UserInfo2),
                               eTodoVault:write(NewUserInfo1),
                               eTodoVault:write(NewUserInfo2)
                       end),
    case Result of
        {atomic, ok} -> eTodoPush:notify(User, <<"todo_order">>);
        _ -> ok
    end,
    Result.

reorderWithUndo(Event, User, Parent, Action, State) ->
    case reorderTodo(User, Parent, Action) of
        {atomic, {ok, _OldOrder, false}} ->
            {reply, {atomic, ok}, State};
        {atomic, {ok, OldOrder, true}} ->
            State2 = addToUndo(
                       {Event, {restoreTodoOrder, User, Parent, OldOrder}},
                       State),
            {reply, {atomic, ok}, State2};
        Error ->
            {reply, Error, State}
    end.

reorderTodo(User, Parent, Action) ->
    Result = mnesia:transaction(
      fun() ->
              Pattern = #userInfo{userName = User, parent = Parent, _ = '_'},
              Infos = lists:keysort(
                        #userInfo.row,
                        mnesia:match_object(userInfo, Pattern, write)),
              case reorderTodoInfos(Action, Infos) of
                  {ok, NewInfos} ->
                      OldOrder = [Info#userInfo.uid || Info <- Infos],
                      NewOrder = [Info#userInfo.uid || Info <- NewInfos],
                      case OldOrder =:= NewOrder of
                          true ->
                              {ok, OldOrder, false};
                          false ->
                              writeTodoOrder(NewInfos, 0),
                              {ok, OldOrder, true}
                      end;
                  Error ->
                      Error
              end
      end),
    case Result of
        {atomic, {ok, _, true}} ->
            eTodoPush:notify(User, <<"todo_order">>);
        _ ->
            ok
    end,
    Result.

reorderTodoInfos({move, Uid, BeforeUid}, Infos) ->
    case lists:keyfind(Uid, #userInfo.uid, Infos) of
        false ->
            {error, not_found};
        Source ->
            Remaining = [Info || Info <- Infos,
                         Info#userInfo.uid =/= Uid],
            case BeforeUid of
                undefined ->
                    {ok, Remaining ++ [Source]};
                Uid ->
                    {ok, Infos};
                _ ->
                    insertTodoBefore(Source, BeforeUid, Remaining, [])
            end
    end;
reorderTodoInfos({restore, Order}, Infos) ->
    Requested = [Info || Uid <- Order,
                         Info <- [lists:keyfind(Uid, #userInfo.uid, Infos)],
                         Info =/= false],
    Rest = [Info || Info <- Infos,
                    not lists:member(Info#userInfo.uid, Order)],
    {ok, Requested ++ Rest}.

insertTodoBefore(_Source, _BeforeUid, [], _Prefix) ->
    {error, not_found};
insertTodoBefore(Source, BeforeUid, [Info | Rest], Prefix) ->
    case Info#userInfo.uid =:= BeforeUid of
        true ->
            {ok, lists:reverse(Prefix) ++ [Source, Info | Rest]};
        false ->
            insertTodoBefore(Source, BeforeUid, Rest, [Info | Prefix])
    end.

writeTodoOrder([], _Row) ->
    ok;
writeTodoOrder([Info | Rest], Row) ->
    Updated = Info#userInfo{row = Row},
    case Updated =:= Info of
        true ->
            ok;
        false ->
            delete_object(Info),
            eTodoVault:write(Updated)
    end,
    writeTodoOrder(Rest, Row + 1).

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
makeETodo(#todo{uid         = Uid,
                priority    = Priority,
                status      = Status,
                doneTime    = DoneTime,
                dueTime     = DueTime,
                createTime  = CreateTime,
                comment     = Comment,
                description = Desc,
                progress    = Progress,
                sharedWith  = SharedWith,
                owner       = Owner}, User, Columns) ->
    ShareText  = makeStr(default(SharedWith, [User])),
    Lists      = doGetLists(User, Uid),
    HasSubTodo = (match(#userInfo{parent = Uid, _ = '_'}) =/= []),
    #etodo{status         = toStr(Status),
           statusCol      = col(?status, Columns),
           statusDB       = Status,
           priority       = toStr(Priority),
           priorityCol    = col(?prio, Columns),
           priorityDB     = Priority,
           owner          = default(Owner, User),
           ownerCol       = col(?owner, Columns),
           dueTime        = toStr(DueTime),
           dueTimeCol     = col(?dueTime, Columns),
           dueTimeDB      = DueTime,
           description    = toStr(Desc),
           descriptionCol = col(?description, Columns),
           comment        = toStr(Comment),
           commentCol     = col(?comment, Columns),
           sharedWith     = ShareText,
           sharedWithCol  = col(?sharedWith, Columns),
           sharedWithDB   = default(SharedWith, [User]),
           createTime     = toStr(CreateTime),
           createTimeCol  = col(?createTime, Columns),
           createTimeDB   = CreateTime,
           doneTime       = toStr(DoneTime),
           doneTimeCol    = col(?doneTimestamp, Columns),
           doneTimeDB     = DoneTime,
           hasSubTodo     = HasSubTodo,
           uid            = toStr(Uid),
           uidCol         = col(?uid, Columns),
           uidDB          = Uid,
           progress       = Progress,
           lists          = makeStr(Lists),
           listsDB        = Lists};
makeETodo(Uid, User, Columns) ->
    case read(todo, Uid) of
        Todo = #todo{} ->
            makeETodo(Todo, User, Columns);
        undefined ->
            case vaultTaskExists(Uid) of
                true -> undefined;
                false ->
            eLog:log(error, ?MODULE, makeETodo, [Uid],
                     "No todo for uid... corrupt database?", ?LINE),
            %% Remove object
            mnesia:transaction(
              fun() ->
                      UserInfos = match(#userInfo{uid = Uid, _ = '_'}),
                      [deleteObject(UserInfo) || UserInfo <- UserInfos]
              end),
            undefined
            end
    end.

vaultTaskExists(Uid) ->
    {atomic, Found} = mnesia:transaction(fun() -> eTodoVault:protected(Uid) end),
    Found.

grantVault(Id, Key, State = #state{vaultKeys = Keys}) ->
    Context = get(etodo_vault_request_context),
    Until = erlang:monotonic_time(second) + 600,
    erlang:send_after(600000, self(), expireVaults),
    State#state{vaultKeys = maps:put({Context, Id}, {Key, Until}, Keys),
                undo = [], redo = []}.

guardVaultRequest({updateTodo, Todo = #todo{uid = Uid}}) ->
    guardVaultUid(Uid),
    case eTodoVault:protected(Uid) of
        true ->
            case eTodoVault:read(todo, Uid) of
                [] -> mnesia:abort(task_not_found);
                [_] -> eTodoVault:validate_private(Todo)
            end;
        false -> ok
    end,
    ok;
guardVaultRequest({updateTodo, #diff{uid = Uid}}) ->
    guardVaultUid(Uid),
    case {eTodoVault:protected(Uid), eTodoVault:read(todo, Uid)} of
        {true, []} -> mnesia:abort(task_not_found);
        _ -> ok
    end;
guardVaultRequest({delTodo, Uid}) -> guardVaultUid(Uid);
guardVaultRequest({delTodo, Uid, _}) -> guardVaultUid(Uid);
guardVaultRequest({delTodo, Uid, _, _}) -> guardVaultUid(Uid);
guardVaultRequest({assignLists, User, Uid, Lists}) ->
    guardVaultUid(Uid),
    case eTodoVault:task_vault(Uid) of
        undefined -> ok;
        Id ->
            case lists:any(fun(Parent) ->
                               eTodoVault:list_vault(User, Parent) =:= Id
                           end, Lists) of
                true -> ok;
                false -> mnesia:abort(protected_membership_required)
            end
    end;
guardVaultRequest({saveTime, Uid, _, _}) -> guardVaultUid(Uid);
guardVaultRequest({saveWorkDesc, Uid, _, _, _}) -> guardVaultUid(Uid);
guardVaultRequest({logWork, _, Uid, _, _, _}) -> guardVaultUid(Uid);
guardVaultRequest({moveTodosToTaskList, User, ToList, FromLists}) ->
    lists:foreach(fun(List) ->
        case eTodoVault:list_vault(User, List) of
            undefined -> ok;
            _ when List =:= ToList -> ok;
            _ -> mnesia:abort(unprotect_before_deleting)
        end
    end, FromLists);
guardVaultRequest(_) -> ok.

guardVaultUid(Uid) ->
    case eTodoVault:task_vault(Uid) of
        undefined -> ok;
        Id -> eTodoVault:key(Id), ok
    end.

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
getColumns(User, Columns) ->
    Cols = [{getCol(User, Colum, Def), Desc} || {Colum, Def, Desc} <- Columns],
    lists:keysort(1, Cols).

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
filter(_ETodo, []) -> true;
filter(undefined, _Filter) ->
    %% Corrupt database.
    false;
filter(ETodo = #etodo{status = Status, priority = Prio}, Filter) ->
    case filterStatus(Status, Filter) of
        error ->
            eLog:log(debug, ?MODULE, filter, [ETodo#etodo.uidDB, Status],
                     "Unknown status, do not show", ?LINE),
            false;
        true ->
            case filterPrio(Prio, Filter) of
                error ->
                    eLog:log(debug, ?MODULE, filter, [ETodo#etodo.uidDB, Prio],
                             "Unknown priority, do not show", ?LINE),
                    false;
                Else ->
                    Else
            end;
        false ->
            false
    end.

filterStatus(Status, Filter) ->
    case Status of
        ?descPlanning   -> not lists:member(?statusPlanning,   Filter);
        ?descInProgress -> not lists:member(?statusInProgress, Filter);
        ?descDone       -> not lists:member(?statusDone,       Filter);
        ?descNone       -> not lists:member(?statusNone,       Filter);
        _               -> error
    end.

filterPrio(Prio, Filter) ->
    case Prio of
        ?descLow     -> not lists:member(?prioLow,    Filter);
        ?descMedium  -> not lists:member(?prioMedium, Filter);
        ?descHigh    -> not lists:member(?prioHigh,   Filter);
        ?descNone    -> not lists:member(?prioNone,   Filter);
        _            -> error
    end.

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
search(_ETodo, _SearchText, []) ->
    false;
search(_, "", _) ->
    true;

search(ETodo, "re~" ++ SearchText, [Col|Rest]) ->
    ColText = getField(Col, ETodo),
    searchRegex(ETodo, SearchText, ColText, Rest);
search(ETodo, "Re~" ++ SearchText, [Col|Rest]) ->
    ColText = getField(Col, ETodo),
    searchRegex(ETodo, SearchText, ColText, Rest);
search(ETodo, "RE~" ++ SearchText, [Col|Rest]) ->
    ColText = getField(Col, ETodo),
    searchRegex(ETodo, SearchText, ColText, Rest);

%% Keep all todos for advanced search
search(_ETodo, "as~" ++ _SearchText, _Cols) ->
    true;
search(_ETodo, "As~" ++ _SearchText, _Cols) ->
    true;
search(_ETodo, "AS~" ++ _SearchText, _Cols) ->
    true;

search(ETodo, SearchText, [Col|Rest]) ->
    ColText = getField(Col, ETodo),
    case catch string:str(string:to_lower(ColText),
                          string:to_lower(SearchText)) of
        0 ->
            search(ETodo, SearchText, Rest);
        _ ->
            true
    end.

searchRegex(ETodo, RegExText, ColText, Rest) ->
    case catch re:run(ColText, RegExText) of
        {match, _} ->
            true;
        _ ->
            search(ETodo, "re~" ++ RegExText, Rest)
    end.

%% Adds the kept task to the shown ones, at its place in the list.
keep([], _All, Shown) ->
    Shown;
keep([#etodo{uidDB = Uid} | _], All, Shown) ->
    case lists:keymember(Uid, #etodo.uidDB, Shown) of
        true ->
            Shown;
        false ->
            ShownUids = [U || #etodo{uidDB = U} <- Shown],
            [ETodo || ETodo = #etodo{uidDB = U} <- All,
                      U =:= Uid orelse lists:member(U, ShownUids)]
    end.

advSearch(User, "as~" ++ SearchText, ETodos) ->
    doAdvSearch(User, SearchText, ETodos);
advSearch(User, "As~" ++ SearchText, ETodos) ->
    doAdvSearch(User, SearchText, ETodos);
advSearch(User, "AS~" ++ SearchText, ETodos) ->
    doAdvSearch(User, SearchText, ETodos);
advSearch(_User, _SearchText, ETodos) ->
    ETodos.

doAdvSearch(User, SearchText, ETodos) ->
    case catch parseAdvSearch(start, SearchText, [], []) of
        {'EXIT', _Reason} ->
            ePeerEM:sendMsg(system, [User], systemEntry,
                            "Syntax error in search field."),
            eLog:log(debug, ?MODULE, parseAdvSearch, [],
                     "Syntax error in search field.", ?LINE),
            [];
        {error, _Left} ->
            ePeerEM:sendMsg(system, [User], systemEntry,
                            "Syntax error in search field."),
            [];
        TokenizedSearch ->
            executeSearch(User, TokenizedSearch, ETodos)
    end.

executeSearch(User, TokenizedSearch, ETodos) ->
    case catch execSearch(TokenizedSearch, [], ETodos) of
        {'EXIT', _Reason} ->
            ePeerEM:sendMsg(system, [User], systemEntry,
                            "Search failed..."),
            eLog:log(debug, ?MODULE, execSearch, [],
                     "Search failed...", ?LINE),
            [];
        Result ->
            Result
    end.

execSearch([], Result, _ETodos) ->
    Result;

execSearch([$(|TokenizedSearch], [], ETodos) ->
    {Content, Rest} = findMatchingParam(TokenizedSearch),
    Result = execSearch(Content, [], ETodos),
    execSearch(Rest, Result, ETodos);

execSearch(['not', $(|Rest], Result1, ETodos) ->
    {Content, Rest2} = findMatchingParam(Rest),
    Result2 = execSearch(Content, [], ETodos),
    execSearch(Rest2, empty(Result1, ETodos) -- Result2, ETodos);
execSearch(['or', $(|Rest], Result1, ETodos) ->
    {Content, Rest2} = findMatchingParam(Rest),
    Result2 = execSearch(Content, [], ETodos),
    Result3 = sets:union(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest2, sets:to_list(Result3), ETodos);
execSearch(['and', $(|Rest], Result1, ETodos) ->
    {Content, Rest2} = findMatchingParam(Rest),
    Result2 = execSearch(Content, [], ETodos),
    Result3 = sets:intersection(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest2, sets:to_list(Result3), ETodos);

execSearch(['not', 'not'|Rest], Result, ETodos) ->
    execSearch(Rest, Result, ETodos);
execSearch(['or', 'not', {list, LName}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     Lists = ETodo#etodo.listsDB,
                     not lists:member(LName, Lists)
             end,
    Result2 = lists:filter(Filter, ETodos),
    Result3 = sets:union(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest, sets:to_list(Result3), ETodos);
execSearch(['or', 'not', {Columns, SearchText}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     not search(ETodo, SearchText, Columns)
             end,
    Result2 = lists:filter(Filter, ETodos),
    Result3 = sets:union(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest, sets:to_list(Result3), ETodos);
execSearch(['and', 'not', {list, LName}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     Lists = ETodo#etodo.listsDB,
                     not lists:member(LName, Lists)
             end,
    Result2 = lists:filter(Filter, ETodos),
    Result3 = sets:intersection(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest, sets:to_list(Result3), ETodos);
execSearch(['and', 'not', {Columns, SearchText}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     not search(ETodo, SearchText, Columns)
             end,
    Result2 = lists:filter(Filter, ETodos),
    Result3 = sets:intersection(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest, sets:to_list(Result3), ETodos);
execSearch(['not', {list, LName}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     Lists = ETodo#etodo.listsDB,
                     lists:member(LName, Lists)
             end,
    Result2 = lists:filter(Filter, ETodos),
    execSearch(Rest, empty(Result1, ETodos) -- Result2, ETodos);
execSearch(['not', {Columns, SearchText}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     search(ETodo, SearchText, Columns)
             end,
    Result2 = lists:filter(Filter, ETodos),
    execSearch(Rest, empty(Result1, ETodos) -- Result2, ETodos);
execSearch(['or', {list, LName}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     Lists = ETodo#etodo.listsDB,
                     lists:member(LName, Lists)
             end,
    Result2 = lists:filter(Filter, ETodos),
    Result3 = sets:union(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest, sets:to_list(Result3), ETodos);
execSearch(['or', {Columns, SearchText}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     search(ETodo, SearchText, Columns)
             end,
    Result2 = lists:filter(Filter, ETodos),
    Result3 = sets:union(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest, sets:to_list(Result3), ETodos);
execSearch(['and', {list, LName}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     Lists = ETodo#etodo.listsDB,
                     lists:member(LName, Lists)
             end,
    Result2 = lists:filter(Filter, ETodos),
    Result3 = sets:intersection(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest, sets:to_list(Result3), ETodos);
execSearch(['and', {Columns, SearchText}|Rest], Result1, ETodos) ->
    Filter = fun(ETodo) ->
                     search(ETodo, SearchText, Columns)
             end,
    Result2 = lists:filter(Filter, ETodos),
    Result3 = sets:intersection(sets:from_list(Result1), sets:from_list(Result2)),
    execSearch(Rest, sets:to_list(Result3), ETodos);

execSearch([{list, LName}|Rest], [], ETodos) ->
    Filter = fun(ETodo) ->
                     Lists = ETodo#etodo.listsDB,
                     lists:member(LName, Lists)
             end,
    Result = lists:filter(Filter, ETodos),
    execSearch(Rest, Result, ETodos);
execSearch([{Columns, SearchText}|Rest], [], ETodos) ->
    Filter = fun(ETodo) ->
                     search(ETodo, SearchText, Columns)
             end,
    Result = lists:filter(Filter, ETodos),
    execSearch(Rest, Result, ETodos).

empty([], Value) ->
    Value;
empty(Value, _) ->
    Value.

%% Done, reverse result.
parseAdvSearch(_State, "", [], ParsedExpr) ->
    lists:reverse(ParsedExpr);
parseAdvSearch(_State, "", {Type, Token}, ParsedExpr) ->
    Token2 = lists:flatten(Token),
    lists:reverse([{Type, Token2}|ParsedExpr]);

%% Parse List or Name
parseAdvSearch(start, [$@|SearchText], [], ParsedExpr) ->
    parseAdvSearch(list, SearchText, {list, []}, ParsedExpr);
parseAdvSearch(start, [$$|SearchText], [], ParsedExpr) ->
    parseAdvSearch(name, SearchText, {name, []}, ParsedExpr);
parseAdvSearch(start, [${|SearchText], [], ParsedExpr) ->
    parseAdvSearch(search, SearchText, {[], []}, ParsedExpr);
parseAdvSearch(start, [$}|SearchText], [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ParsedExpr);

%% Find single char tokens
parseAdvSearch(start, [Char|SearchText], [], ParsedExpr)
  when (Char == $() or (Char == $)) ->
    parseAdvSearch(start, SearchText, [], [Char|ParsedExpr]);

%% Remove whitespace
parseAdvSearch(start, [Char|SearchText], [], ParsedExpr)
  when (Char == 32) or (Char == 10) or (Char == 9) ->
    parseAdvSearch(start, SearchText, [], ParsedExpr);
parseAdvSearch(search, [Char|SearchText], {[], []}, ParsedExpr)
  when (Char == 32) or (Char == 10) or (Char == 9) ->
    parseAdvSearch(search, SearchText, {[], []}, ParsedExpr);
parseAdvSearch(StateName, [Char|SearchText], {Type, []}, ParsedExpr)
  when ((StateName == searchColumn) or (StateName == searchText))
       and  ((Char == 32) or (Char == 10) or (Char == 9)) ->
    parseAdvSearch(StateName, SearchText, {Type, []}, ParsedExpr);

%% Parse logical operators
parseAdvSearch(start, "and" ++ SearchText, [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ['and'|ParsedExpr]);
parseAdvSearch(start, "And" ++ SearchText, [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ['and'|ParsedExpr]);
parseAdvSearch(start, "AND" ++ SearchText, [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ['and'|ParsedExpr]);

parseAdvSearch(start, "or" ++ SearchText, [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ['or'|ParsedExpr]);
parseAdvSearch(start, "Or" ++ SearchText, [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ['or'|ParsedExpr]);
parseAdvSearch(start, "OR" ++ SearchText, [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ['or'|ParsedExpr]);

parseAdvSearch(start, "not" ++ SearchText, [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ['not'|ParsedExpr]);
parseAdvSearch(start, "Not" ++ SearchText, [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ['not'|ParsedExpr]);
parseAdvSearch(start, "NOT" ++ SearchText, [], ParsedExpr) ->
    parseAdvSearch(start, SearchText, [], ['not'|ParsedExpr]);

%% Parse Quoted String
parseAdvSearch(qString, [$"|SearchText], {list, Token}, ParsedExpr) ->
    Token2 = checkSubList(lists:flatten(Token)),
    parseAdvSearch(start, SearchText, [], [{list, Token2}|ParsedExpr]);
parseAdvSearch(qString, [$"|SearchText], {Type, Token}, ParsedExpr) ->
    Token2 = lists:flatten(Token),
    parseAdvSearch(start, SearchText, [], [{Type, Token2}|ParsedExpr]);
parseAdvSearch(qString, [$\\, Char|SearchText], {Type, Token}, ParsedExpr) ->
    parseAdvSearch(qString, SearchText, {Type, [Token, $\\, Char]}, ParsedExpr);
parseAdvSearch(qString, [Char|SearchText], {Type, Token}, ParsedExpr) ->
    parseAdvSearch(qString, SearchText, {Type, [Token, Char]}, ParsedExpr);

%% Parse List
parseAdvSearch(list, [$"|SearchText], {list, []}, ParsedExpr) ->
    parseAdvSearch(qString, SearchText, {list, []}, ParsedExpr);

%% Parse Name
parseAdvSearch(name, [$"|SearchText], {name, []}, ParsedExpr) ->
    parseAdvSearch(qString, SearchText, {name, []}, ParsedExpr);

%% Parse normal search
parseAdvSearch(search, [$[|SearchText], {[], []}, ParsedExpr) ->
    parseAdvSearch(searchColumn, SearchText, {[], []}, ParsedExpr);

parseAdvSearch(searchColumn, [$,|SearchText], {Type, Token}, ParsedExpr) ->
    Token2 = eTodoUtils:taskInternal(lists:flatten(Token)),
    parseAdvSearch(searchColumn, SearchText, {[Token2|Type], []}, ParsedExpr);
parseAdvSearch(searchColumn, [$]|SearchText], {Type, Token}, ParsedExpr) ->
    Token2 = eTodoUtils:taskInternal(lists:flatten(Token)),
    parseAdvSearch(searchText, SearchText, {[Token2|Type], []}, ParsedExpr);
parseAdvSearch(searchColumn, [Char|SearchText], {Type, Token}, ParsedExpr) ->
    parseAdvSearch(searchColumn, SearchText, {Type, [Token, Char]}, ParsedExpr);

parseAdvSearch(searchText, [$,|SearchText], {Type, []}, ParsedExpr) ->
    parseAdvSearch(searchText, SearchText, {Type, []}, ParsedExpr);
parseAdvSearch(searchText, [$"|SearchText], {Type, []}, ParsedExpr) ->
    parseAdvSearch(qString, SearchText, {Type, []}, ParsedExpr);

parseAdvSearch(_State, SearchText, _Token, _ParsedExpr) ->
    {error, SearchText}.

findMatchingParam(TokenizedSearch) ->
    findMatchingParam(TokenizedSearch, [], []).

findMatchingParam([$)|Rest], Content, []) ->
    {lists:reverse(Content), Rest};
findMatchingParam([$(|Rest], Content, Params) ->
    findMatchingParam(Rest, [$(|Content], [$)|Params]);
findMatchingParam([$)|Rest], Content, Params) ->
    findMatchingParam(Rest, [$)|Content], Params -- [$)]);
findMatchingParam([Char|Rest], Content, Params) ->
    findMatchingParam(Rest, [Char|Content], Params).

%% Sublists have integer names.
checkSubList(Value) when is_list(Value) ->
    case catch list_to_integer(Value) of
        {'EXIT', _} ->
            Value;
        Value2 ->
            Value2
    end.

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
sort(User, Result) ->
    Config  = readConfig(listCfg, User, sorted),
    Sorting = default(getField(listCfg, sorted, Config), default),
    sortResult(Result, Sorting).

sortResult(Result, default) ->
    Result;
sortResult(Result, {ascending, ColName}) ->
    lists:keysort(sortCol(ColName), Result);
sortResult(Result, {descending, ColName}) ->
    lists:reverse(lists:keysort(sortCol(ColName), Result)).

sortCol(?uid)           -> #etodo.uidDB;
sortCol(?status)        -> #etodo.status;
sortCol(?prio)          -> #etodo.priority;
sortCol(?dueTime)       -> #etodo.dueTime;
sortCol(?description)   -> #etodo.description;
sortCol(?comment)       -> #etodo.comment;
sortCol(?sharedWith)    -> #etodo.sharedWith;
sortCol(?createTime)    -> #etodo.createTime;
sortCol(?doneTimestamp) -> #etodo.doneTime;
sortCol(?owner)         -> #etodo.owner.

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
doMoveTodosToTaskList(User, ToList, Lists) ->
    case mnesia:transaction(fun() ->
        lists:foreach(fun(List) ->
            Objects = eTodoVault:match(
                        #userInfo{userName = User, parent = List, _ = '_'}),
            lists:foreach(fun(Object) ->
                delete_object(Object),
                case ToList of
                    ?defTaskList -> ok;
                    _ -> eTodoVault:write(Object#userInfo{parent = ToList})
                end
            end, Objects)
        end, Lists),
        ok
    end) of
        {atomic, ok} -> ok;
        {aborted, Reason} -> throw({aborted, Reason})
    end.

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
doAssignLists(User, Uid, Lists) ->
    OldUserInfo = match(#userInfo{userName = User, uid = Uid, _ = '_'}),
    {mnesia:transaction(fun() -> writeAssignments(User, Uid, OldUserInfo, Lists) end),
     OldUserInfo}.

editAssignments(_, _, []) -> unchanged;
editAssignments(User, Uid, Requested) ->
    [#userCfg{lists = Configured}] = mnesia:read(userCfg, User),
    Available = [?defTaskList | default(Configured, [])],
    Old = mnesia:match_object(#userInfo{userName = User, uid = Uid, _ = '_'}),
    Parents = [P || #userInfo{parent = P} <- Old],
    Extra = Parents -- Available,
    Chosen = lists:usort([?defTaskList | Extra ++
                          [L || L <- Requested, lists:member(L, Available)]]),
    case lists:usort(Parents) of
        Chosen -> unchanged;
        _ ->
            guardVaultRequest({assignLists, User, Uid, Chosen}),
            writeAssignments(User, Uid, Old, Chosen),
            {Chosen, Old}
    end.

writeAssignments(User, Uid, OldUserInfo, Lists) ->
    {Remove, Add} = modifyAssignments(User, Uid, OldUserInfo, Lists, {[], []}),
    [deleteObject(UserInfo) || UserInfo <- Remove],
    [eTodoVault:write(UserInfo) || UserInfo <- Add].

undoAssignLists(User, Uid, UndoInfo) ->
    OldUserInfo = match(#userInfo{userName = User, uid = Uid, _ = '_'}),
    mnesia:transaction(
      fun() ->
              [deleteObject(UserInfo) || UserInfo <- OldUserInfo],
              [eTodoVault:write(UserInfo) || UserInfo <- UndoInfo]
      end).

modifyAssignments(_User, _Uid, [], [], Acc) ->
    Acc;
modifyAssignments(User, Uid, [], [NewList|Rest], {Remove, Add}) ->
    Row = doGetRow(User, NewList),
    UserInfo = #userInfo{userName = User,
                         uid      = Uid,
                         parent   = NewList,
                         row      = Row},
    modifyAssignments(User, Uid, [], Rest, {Remove, [UserInfo|Add]});
modifyAssignments(User, Uid, [UserInfo|UserInfos], Lists, {Rem, Add}) ->
    List = UserInfo#userInfo.parent,
    case lists:member(List, Lists) of
        true ->
            Lists2 = Lists -- [List],
            modifyAssignments(User, Uid, UserInfos, Lists2, {Rem, Add});
        false ->
            Rem2 = [UserInfo|Rem],
            modifyAssignments(User, Uid, UserInfos, Lists, {Rem2, Add})
    end.

%% The vault index read and all writes (including first-time membership) must
%% share a transaction; a queued peer message may predate list protection.
writePeerTodo(User, Update, Mode)
  when is_record(Update, todo); is_record(Update, diff) ->
    Uid = element(2, Update),
    case is_integer(Uid) andalso not eTodoVault:protected(Uid) of
        true -> writePeerTodo(User, Update, Mode, mnesia:read(todo, Uid, write));
        false -> ignored
    end;
writePeerTodo(_, _, _) -> ignored.

writePeerTodo(User, Todo = #todo{uid = Uid}, Mode, []) when Mode =/= existing ->
    Infos = mnesia:match_object(#userInfo{userName = User, parent = ?defTaskList,
                                         _ = '_'}),
    Row = lists:max([-1 | [R || #userInfo{row = R} <- Infos]]) + 1,
    Info = #userInfo{userName = User, uid = Uid, parent = ?defTaskList, row = Row},
    [mnesia:delete_object(I) || I = #userInfo{uid = Id} <- Infos, Id =:= Uid],
    mnesia:write(Info),
    mnesia:write(Todo),
    {changed, {created, Todo, Row}, {{addTodo, Info, Todo}, {delTodo, Uid}}};
writePeerTodo(_, _, new, _) -> ignored;
writePeerTodo(_, Diff = #diff{diff = Edits}, _, [Old]) ->
    case lists:all(fun({Field, _}) when is_integer(Field),
                                        Field > #todo.uid, Field =< #todo.owner -> true;
                      (_) -> false
                   end, Edits) of
        true -> writePeerUpdate(applyDiff(Diff, Old), Old);
        false -> ignored
    end;
writePeerTodo(_, Todo = #todo{}, _, [Old]) -> writePeerUpdate(Todo, Old);
writePeerTodo(_, _, _, _) -> ignored.

writePeerUpdate(Todo, Todo) -> {updated, Todo};
writePeerUpdate(Todo, Old) ->
    mnesia:write(Todo),
    {changed, {updated, Todo}, {{updateTodo, Todo}, {updateTodo, calcDiff(Old, Todo)}}}.

doGetRow(User, NewList) ->
    List = match(#userInfo{userName = User, parent = NewList, _ = '_'}),
    lists:max([-1|[RowNr || #userInfo{row = RowNr} <- List]]) + 1.

publicTodos() ->
    %% A legacy plaintext duplicate is not evidence that a task is public.
    case mnesia:transaction(fun() ->
        [T || T = #todo{uid = Uid} <- mnesia:match_object(#todo{_ = '_'}),
              not eTodoVault:protected(Uid)]
    end) of
        {atomic, Public} -> Public;
        {aborted, _} -> []
    end.

getTodosSharedWith(User1, User2, Result) ->
    getTodosSharedWith(User1, User2, Result, []).

getTodosSharedWith(_User1, _User2, [], Acc) ->
    lists:keysort(#todo.uid, Acc);
getTodosSharedWith(User1, User2, [Todo|Rest], Acc) ->
    case lists:member(User1, default(Todo#todo.sharedWith, [])) of
        true ->
            case lists:member(User2, default(Todo#todo.sharedWith, [])) of
                true ->
                    getTodosSharedWith(User1, User2, Rest, [Todo | Acc]);
                false ->
                    getTodosSharedWith(User1, User2, Rest, Acc)
            end;
        false ->
            getTodosSharedWith(User1, User2, Rest, Acc)
    end.

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
doGetLists(User, Uid) ->
    UserInfos = match(#userInfo{userName = User, uid = Uid, _ = '_'}),
    case UserInfos of
        [] ->
            [?defTaskList]; %% This is a newly made task.
        UserInfos ->
            lists:sort([toStr(List) || #userInfo{parent = List} <- UserInfos])
    end.

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
calcDiff(NewTodo = #todo{sharedWith = Shares},
         OldTodo = #todo{sharedWith = Shares}) ->
    Diff = calcDiffs(NewTodo, OldTodo,
                     [#todo.priority,
                      #todo.status,
                      #todo.doneTime,
                      #todo.dueTime,
                      #todo.createTime,
                      #todo.description,
                      #todo.comment,
                      #todo.progress,
                      #todo.owner], []),
    #diff{uid = NewTodo#todo.uid, diff = Diff};
calcDiff(NewTodo, _OldTodo) ->
    %% Share complete task when shares have been modified or old task undefined.
    NewTodo.

calcDiffs(_NewTodo, _OldTodo, [], Diff) ->
    Diff;
calcDiffs(NewTodo, OldTodo, [Element|Rest], Diff) ->
    Diff2 = calcDiff(element(Element, NewTodo),
                     element(Element, OldTodo),
                     Element, Diff),
    calcDiffs(NewTodo, OldTodo, Rest, Diff2).

calcDiff(Value,  Value,  _Element, Diff) -> Diff;
calcDiff(Value1, Value2,  Element, Diff) when is_list(Value1),
                                              is_list(Value2) ->
    [{Element, calcStringDiff(Value1, Value2)} | Diff];
calcDiff(Value1, _Value2, Element, Diff) -> [{Element, Value1} | Diff].

calcStringDiff(New, Old) ->
    RNew = lists:reverse(New),
    ROld = lists:reverse(Old),
    calcStringDiff(New, Old, 0, RNew, ROld, 0, length(New), length(Old)).

calcStringDiff(Str,  [], Pos, _RStr, [], RPos, LenNew, LenOld)
  when Pos  =/= 0, RPos =/= 0, ((LenNew - LenOld) > 0) ->
    %% Text has been added in the middle of the string.

    %% Make sure no overlap occurred.
    RPos2 = case (Pos >= (LenOld - RPos)) of
                true ->
                    %% Overlap when parsing old content.
                    LenOld - Pos;
                false ->
                    RPos
            end,

    {sub, Pos, string:substr(Str, 1, length(Str) - RPos2)};
calcStringDiff(_Str,  [], Pos, _RStr, [], RPos, LenNew, LenOld)
  when Pos  =/= 0, RPos =/= 0 ->
    %% Text has been removed in the middle of the string.
    {sub, Pos, LenNew - LenOld};
calcStringDiff(Str1,  [], Pos, _RStr1, [], RPos, _, _) when Pos >= RPos ->
    {Pos, Str1};
calcStringDiff(_Str1, [], Pos, RStr1,  [], RPos, _, _) when RPos > Pos  ->
    {rev, RPos, RStr1};
calcStringDiff([Char|Str1],   [Char|Str2],   Pos,
               [RChar|RStr1], [RChar|RStr2], RPos, New, Old) ->
    calcStringDiff(Str1, Str2, Pos + 1, RStr1, RStr2, RPos + 1, New, Old);
calcStringDiff([Char|Str1], [Char|Str2], Pos, RStr1, _RStr2, RPos, New, Old) ->
    calcStringDiff(Str1, Str2, Pos + 1, RStr1, [], RPos, New, Old);
calcStringDiff(Str1, _Str2, Pos, [RChar|RStr1], [RChar|RStr2], RPos, New, Old) ->
    calcStringDiff(Str1, [], Pos, RStr1, RStr2, RPos + 1, New, Old);
calcStringDiff(Str1,  _Str2,  Pos, RStr1, _RStr2, RPos, New, Old) ->
    calcStringDiff(Str1, [], Pos, RStr1, [], RPos, New, Old).

%%--------------------------------------------------------------------
%% @doc
%% @spec
%% @end
%%--------------------------------------------------------------------
applyDiff(#diff{diff = []}, Todo) ->
    Todo;
applyDiff(Diff = #diff{diff = [{Element, {Pos, Add}} | Rest]}, Todo)
  when is_integer(Pos), is_list(Rest) ->
    OldValue = element(Element, Todo),
    NewValue = string:substr(OldValue, 1, Pos) ++ Add,
    applyDiff(Diff#diff{diff = Rest}, setelement(Element, Todo, NewValue));
applyDiff(Diff = #diff{diff = [{Element, {rev, Pos, Add}} | Rest]}, Todo)
  when is_integer(Pos), is_list(Rest) ->
    OldValue = lists:reverse(element(Element, Todo)),
    NewValue = lists:reverse(string:substr(OldValue, 1, Pos) ++ Add),
    applyDiff(Diff#diff{diff = Rest}, setelement(Element, Todo, NewValue));
applyDiff(Diff = #diff{diff = [{Element, {sub, Pos, Len}} | Rest]}, Todo)
  when is_integer(Pos), is_list(Rest), is_integer(Len) ->
    OldValue = element(Element, Todo),
    NewValue = string:substr(OldValue, 1, Pos) ++
        string:substr(OldValue, 1 + Pos - Len),
    applyDiff(Diff#diff{diff = Rest}, setelement(Element, Todo, NewValue));
applyDiff(Diff = #diff{diff = [{Element, {sub, Pos, Str}} | Rest]}, Todo)
  when is_integer(Pos), is_list(Rest), is_list(Str) ->
    OldValue = element(Element, Todo),
    NewValue = string:substr(OldValue, 1, Pos) ++ Str ++
        string:substr(OldValue, 1 + Pos),
    applyDiff(Diff#diff{diff = Rest}, setelement(Element, Todo, NewValue));
applyDiff(Diff = #diff{diff = [{Element, NewValue} | Rest]}, Todo) ->
    applyDiff(Diff#diff{diff = Rest}, setelement(Element, Todo, NewValue)).

%%--------------------------------------------------------------------
%% @doc
%% Summarize logged work
%% @spec
%% @end
%%--------------------------------------------------------------------
tot(WorkedTime) ->
    tot(WorkedTime, {0, 0}).

tot([], {SumHours, SumMin}) ->
    SumHours2   = SumHours + (SumMin div 60),
    SumMinutes2 = SumMin rem 60,
    time(SumHours2) ++ ":" ++ time(SumMinutes2);
tot([#logWork{hours = Hours, minutes = Min}|Rest], {SumHours, SumMin}) ->
    tot(Rest, {SumHours + Hours, SumMin + Min}).

time(Min) when Min < 10 ->
    "0" ++ integer_to_list(Min);
time(Min) ->
    integer_to_list(Min).

%%--------------------------------------------------------------------
%% @doc
%% Summarize logged work
%% @spec
%% @end
%%--------------------------------------------------------------------
totInt(WorkedTime) ->
    totInt(WorkedTime, {0, 0}).

totInt([], {SumHours, SumMin}) ->
    SumHours2   = SumHours + (SumMin div 60),
    SumMinutes2 = SumMin rem 60,
    {SumHours2,  SumMinutes2};
totInt([#logWork{hours = Hours, minutes = Min}|Rest], {SumHours, SumMin}) ->
    totInt(Rest, {SumHours + Hours, SumMin + Min}).

%%--------------------------------------------------------------------
%% @doc
%% Get Work log data for task.
%% @spec
%% @end
%%--------------------------------------------------------------------
showInWorkLog(LW) ->
    WorkDesc = default(matchOne(#workDesc{uid = LW#logWork.uid, _ = '_'}),
                       #workDesc{}),
    case  WorkDesc#workDesc.showInWorkLog == true of
        true ->
            true;
        false ->
            ({LW#logWork.hours, LW#logWork.minutes} =/= {0, 0}) and
            (LW#logWork.hours =/= undefined) and
            (LW#logWork.minutes =/= undefined)
    end.

addToLoggedWork(LoggedWork, ShowInWL) ->
    EmptyLW = [#logWork{uid = WD#workDesc.uid, hours = 0, minutes = 0} ||
                  WD <-  ShowInWL],
    updateEmptyLW(LoggedWork, EmptyLW).

updateEmptyLW([], SoFar) ->
    SoFar;
updateEmptyLW([LW|Rest], SoFar) ->
    updateEmptyLW(Rest, lists:keystore(LW#logWork.uid, #logWork.uid, SoFar, LW)).

%%--------------------------------------------------------------------
%% @doc
%% Filter messages, keep the ones that From or To FromOrTo.
%% @spec
%% @end
%%--------------------------------------------------------------------
filterMessages(FromOrTo, Messages) ->
    filterMessages(FromOrTo, Messages, []).

filterMessages(_FromOrTo, [], Acc) ->
    lists:reverse(Acc);
filterMessages(FromOrTo, [Message|Rest], Acc) ->
    To   = FromOrTo =/= (FromOrTo -- Message#messages.to),
    From = lists:member(Message#messages.from, FromOrTo),
    case (From or To) of
        true ->
            filterMessages(FromOrTo, Rest, [Message|Acc]);
        false ->
            filterMessages(FromOrTo, Rest, Acc)
    end.

filterMessagesWithType(Types, Messages) ->
    filterMessagesWithType(Types, Messages, []).

filterMessagesWithType(_Types, [], Acc) ->
    lists:reverse(Acc);
filterMessagesWithType(Types, [Message|Rest], Acc) ->
    case lists:member(Message#messages.type, Types) of
        true ->
            filterMessagesWithType(Types, Rest, [Message|Acc]);
        false ->
            filterMessagesWithType(Types, Rest, Acc)
    end.
