%%%-------------------------------------------------------------------
%%% @author Mikael Bylund <mikael.bylund@gmail.com>
%%% @copyright (C) 2012, Mikael Bylund
%%% @doc
%%%
%%% @end
%%% Created : 4 July 2013 by Mikael Bylund <mikael.bylund@gmail.com>
%%%-------------------------------------------------------------------
-module(eGuiEvents).
-author("mikael.bylund@gmail.com").

-include_lib("eTodo/include/eTodo.hrl").

-include_lib("wx/include/wx.hrl").

%% API
-export([storeLinkedFile/3]).

-export([
         aboutMenuEvent/4,
         addBookmarkButtonEvent/4,
         addListButtonEvent/4,
         addOwnerButtonEvent/4,
         addTaskInboxMenuEvent/4,
         addTaskMenuEvent/4,
         backToolEvent/4,
         backupMenuItemEvent/4,
         protectedListsMenuItemEvent/4, taskSecretMenuItemEvent/4,
         bookmarkBtnEvent/4,
         checkBoxUseFilterEvent/4,
         commentAreaSTCEvent/4,
         commentButtonEvent/4,
         commentNotebookEvent/4,
         configureSearchEvent/4,
         copyMenuEvent/4,
         copyToolEvent/4,
         createBookmarkButtonEvent/4,
         createListButtonEvent/4,
         createExternalButtonEvent/4,
         cutMenuEvent/4,
         cutToolEvent/4,
         deleteMenuEvent/4,
         deleteToolEvent/4,
         descNotebookEvent/4,
         descriptionAreaSTCEvent/4,
         dueDatePickerEvent/4,
         dueDateUsedEvent/4,
         exitMenuItemEvent/4,
         forwardToolEvent/4,
         guiEvent/4,
         helpMenu1Event/4,
         linkFileMenuEvent/4,
         linkTimeReportMenuEvent/4,
         linkViewMenuEvent/4,
         listCancelEvent/4,
         listCheckListBoxEvent/4,
         listOkEvent/4,
         loginCancelEvent/4,
         loginMenuItemEvent/4,
         loginOkEvent/4,
         logoutMenuItemEvent/4,
         logWorkButtonEvent/4,
         openWorkLog/2,
         logWorkCancelEvent/4,
         logWorkOkEvent/4,
         mainNotebookEvent/4,
         mainTaskListEvent/5,
         manageBookmarkBoxEvent/4,
         manageBookmarkCancelEvent/4,
         manageBookmarkOkEvent/4,
         manageListBoxEvent/4,
         manageListCancelEvent/4,
         manageListOkEvent/4,
         manageListsButtonEvent/4,
         manageExternalBoxEvent/4,
         manageExternalCancelEvent/4,
         manageExternalOkEvent/4,
         moveColDownButtonEvent/4,
         moveColUpButtonEvent/4,
         moveDownMenuEvent/4,
         moveDownToolEvent/4,
         moveFirstMenuEvent/4,
         moveLastMenuEvent/4,
         moveUpMenuEvent/4,
         moveUpToolEvent/4,
         msgFilterEvent/4,
         msgSettingsButtonEvent/4,
         msgSettingsCancelEvent/4,
         msgSettingsOkEvent/4,
         msgTextWinEvent/4,
         ownerChoiceEvent/4,
         pasteMenuEvent/4,
         pasteToolEvent/4,
         pluginCancelEvent/4,
         pluginMenuItemEvent/4,
         pluginOkEvent/4,
         printMenuItemEvent/4,
         priorityChoiceEvent/4,
         progressInfoEvent/4,
         proxyLinkMenuEvent/4,
         redoMenuEvent/4,
         redoToolEvent/4,
         reminderCancelEvent/4,
         reminderOkEvent/4,
         removeBookmarkButtonEvent/4,
         removeListButtonEvent/4,
         removeExternalButtonEvent/4,
         replyAllMenuEvent/4,
         replyMenuEvent/4,
         restoreMenuItemEvent/4,
         searchCancelEvent/4,
         searchOkEvent/4,
         searchTextEvent/4,
         sendChatMenuEvent/4,
         sendChatText/2,
         sendTyping/1,
         linkFileText/1,
         sendTaskButtonEvent/4,
         setAvatarMenuItemEvent/4,
         setReminderButtonEvent/4,
         settingsCancelEvent/4,
         settingsMenuEvent/4,
         settingsOkEvent/4,
         shareButtonEvent/4,
         smtpEnabledEvent/4,
         sortColumnsBoxEvent/4,
         sortColumnsCancelEvent/4,
         sortColumnsOkEvent/4,
         startDateChangedEvent/1,
         statusChoiceEvent/4,
         taskListChoiceEvent/4,
         timerCancelEvent/4,
         timerOkEvent/4,
         timerToolEvent/4,
         todoDownToolEvent/4,
         todoUpToolEvent/4,
         toggleFilterMenuItemEvent/4,
         toggleDetailsMenuItemEvent/4,
         detailsOnRightMenuItemEvent/4,
         openTaskDetailsMenuItemEvent/4,
         taskDetailsDialogCloseEvent/4,
         undoMenuEvent/4,
         undoToolEvent/4,
         updateBookmarkButtonEvent/4,
         updateListButtonEvent/4,
         updateMenuEvent/4,
         updateExternalButtonEvent/4,
         usePluginsEvent/4,
         userCancelEvent/4,
         userCheckBoxEvent/4,
         emailCheckBoxEvent/4,
         useReminderEvent/4,
         userOkEvent/4,
         userStatusChoiceEvent/4,
         userStatusMsgEvent/4,
         workDateEvent/4,
         workLogReportEvent/4,
         workLogStartDateEvent/4
        ]).

-import(eGuiFunctions, [
                        addTodo/4,
                        appendToPage/4,
                        appendToPage/6,
                        checkStatus/1,
                        checkUndoStatus/1,
                        clearAndInitiate/2,
                        clearMsgCounter/1,
                        clearStatusBar/1,
                        date2wxDate/1,
                        deleteAndUpdate/3,
                        doLogout/2,
                        focusAndSelect/1,
                        focusAndSelect/2,
                        getCheckedItems/1,
                        getTaskList/1,
                        getTodoList/2,
                        getTodoLists/1,
                        getWorkDesc/2,
                        makeETodo/3,
                        obj/2,
                        pos/2,
                        saveColumnSizes/1,
                        setColor/2,
                        setColumnWidth/4,
                        setOwner/3,
                        setPeerStatusIfNeeded/1,
                        setPortrait/2,
                        setSelection/1,
                        setSelection/2,
                        setTaskLists/2,
                        setUnreadMsgs/2,
                        showBookmarkMenu/2,
                        showMenu/4,
                        toClipboard/2,
                        updateGui/3,
                        updateGui/4,
                        updateMsgWindow/2,
                        updateTodo/4,
                        updateTodoInDB/2,
                        updateTodoWindow/1,
                        useFilter/3,
                        userStatusAvailable/1,
                        userStatusUpdate/1,
                        wxDate2Date/1,
                        xrcId/1
                       ]).

-import(eTodoUtils, [
                     cancelTimer/1,
                     default/2,
                     getRootDir/0,
                     getWeekDay/1,
                     makeRef/0,
                     makeStr/1,
                     makeUserStr/1,
                     taskExternal/1,
                     taskInternal/1,
                     toStatusDB/1,
                     toStr/1,
                     tryInt/1
                    ]).

-import(eRows, [
                findIndex/2,
                getETodoAtIndex/2,
                swapRows/3,
                updateRows/2
               ]).

%%====================================================================
%% Component callbacks, don't forget to add them to export list
%%====================================================================

%%====================================================================
%% Menu item exit
%%====================================================================
exitMenuItemEvent(_Type, _Id, _Frame, _State) ->
    stop.

%%====================================================================
%% Menu item logout
%%====================================================================
logoutMenuItemEvent(_Type, _Id, _Frame, State = #guiState{user = User}) ->
    doLogout(User, State).

%%====================================================================
%% Menu item login
%%====================================================================
loginMenuItemEvent(_Type, _Id, _Frame,  State = #guiState{loginDlg = Login}) ->
    UserObj        = wxXmlResource:xrcctrl(Login, "userName",     wxTextCtrl),
    CircleObj      = wxXmlResource:xrcctrl(Login, "circleName",   wxTextCtrl),
    PasswordObj    = wxXmlResource:xrcctrl(Login, "circlePwd",    wxTextCtrl),
    ShowLoginObj   = wxXmlResource:xrcctrl(Login, "showLogin",    wxCheckBox),
    LoginCancelObj = wxXmlResource:xrcctrl(Login, "loginCancel",  wxButton),

    %% Move show login checkbox after cancel button in tab order.
    wxWindow:moveAfterInTabOrder(ShowLoginObj, LoginCancelObj),

    #userCfg{lastUser   = LastUser,
             lastCircle = LastCircle,
             showLogin  = ShowLogin} = eTodoDB:readUserCfg(default),

    wxTextCtrl:setValue(UserObj,   default(LastUser,   "")),
    wxTextCtrl:setValue(CircleObj, default(LastCircle, "eTodo")),
    wxTextCtrl:setValue(PasswordObj, ""),
    wxTextCtrl:setFocus(PasswordObj),
    wxCheckBox:setValue(ShowLoginObj, default(ShowLogin, false)),
    wxTextCtrl:setValue(PasswordObj, ""),

    %% Make sure login dialog is on top.
    wxDialog:show(Login),
    wxDialog:raise(Login),
    wxDialog:setFocus(Login),
    wxTextCtrl:setFocus(PasswordObj),
    State.

loginOkEvent(Type, Id, Frame,  State = #guiState{loginDlg = Login,
                                                 user   = OldUser}) ->
    UserObj      = wxXmlResource:xrcctrl(Login, "userName",   wxTextCtrl),
    CircleObj    = wxXmlResource:xrcctrl(Login, "circleName", wxTextCtrl),
    PasswordObj  = wxXmlResource:xrcctrl(Login, "circlePwd",  wxTextCtrl),
    User         = wxTextCtrl:getValue(UserObj),
    Circle       = wxTextCtrl:getValue(CircleObj),
    Password     = wxTextCtrl:getValue(PasswordObj),
    Default      = eTodoDB:readUserCfg(default),
    wxDialog:hide(Login),
    Md5Pwd = crypto:hash(md5, Password),
    case checkPassword(Frame, Default, User, Circle, Md5Pwd) of
        true ->
            loginToCircle(Default, OldUser,
                          User, Circle, Password, Md5Pwd, State);
        false ->
            loginMenuItemEvent(Type, Id, Frame, State)
    end.

checkPassword(Frame, UserCfg, User, Circle, Password) ->
    case UserCfg#userCfg.oldPwd of
        {User, Circle, Password} ->
            %% Same password as last time.
            true;
        {User, Circle, _Pwd} ->
            %% Warn user, that login was done with a new password
            checkIfLogin(Frame);
        _ ->
            %% New Username or circle, password should be diffrent
            true
    end.

checkIfLogin(Frame) ->
    MsgDlg = wxMessageDialog:new(Frame, "Login to circle using new password?",
                                 [{caption, "New password"},
                                  {style, ?wxYES_NO}]),
    case wxDialog:showModal(MsgDlg) of
        ?wxID_YES ->
            wxDialog:destroy(MsgDlg),
            true;
        ?wxID_NO ->
            wxDialog:destroy(MsgDlg),
            false
    end.

loginToCircle(Default, OldUser, User, Circle, Password, Md5Pwd,
              State = #guiState{loginDlg    = Login,
                                loggedIn    = LoggedIn,
                                frame       = Frame}) ->
    ShowLoginObj = wxXmlResource:xrcctrl(Login, "showLogin",  wxCheckBox),
    ShowLogin    = wxCheckBox:isChecked(ShowLoginObj),
    OldPwd       = {User, Circle, Md5Pwd},
    eTodoDB:saveUserCfg(Default#userCfg{lastUser   = User,
                                        lastCircle = Circle,
                                        showLogin  = ShowLogin,
                                        oldPwd     = OldPwd}),
    wxFrame:setTitle(Frame, "eTodo - " ++ User ++ " (" ++ Circle ++ ")"),
    Clean = doLogout(OldUser, State),
    if LoggedIn -> timer:sleep(4000);
       true     -> ok
    end,
    TodoLists = getTodoLists(User),
    State2 = Clean#guiState{user = User},
    setTaskLists(TodoLists, State2),
    %% Add handler to receive events
    ePeerEM:del_handler(eTodoEH, User),
    ePeerEM:add_handler(eTodoEH, User),
    ePeerEM:connectToCircle(User, Circle, Password),
    %% The web UI and the tunnel need to know the local account.
    application:set_env(eTodo, user, User),
    eTodoAlarm:loggedIn(User),
    UserCfg = eTodoDB:readUserCfg(User),
    ePluginServer:setConfiguredPlugins(default(UserCfg#userCfg.plugins, [])),
    State3 = updateTodoWindow(State2),
    State4 = userStatusAvailable(State3),
    State5 = setUnreadMsgs(User, State4),
    State6 = updateMsgWindow(State5, User),
    eSMTP:setUser(User),
    eSMTP:updateConfig(),

    focusAndSelect(State6#guiState{loggedIn = true}).

loginCancelEvent(_Type, _Id, _Frame,  State = #guiState{loginDlg = Login}) ->
    wxDialog:hide(Login),
    State.

%%====================================================================
%% Backup and restore database
%%====================================================================

protectedListsMenuItemEvent(_Type, _Id, _Frame, State) ->
    eTodoVaultGui:manage(State).

taskSecretMenuItemEvent(_Type, _Id, _Frame, State) ->
    eTodoVaultGui:secret(State).

backupMenuItemEvent(_Type, _Id, Frame,  State) ->
    FileSaveDlg = wxFileDialog:new(Frame, [{style, ?wxFD_SAVE}]),
    wxFileDialog:setFilename(FileSaveDlg, "eTodoDB.bup"),
    case wxFileDialog:showModal(FileSaveDlg) of
        ?wxID_OK ->
            FullPath = wxFileDialog:getPath(FileSaveDlg),
            mnesia:backup(FullPath);
        ?wxID_CANCEL ->
            ok
    end,
    wxFileDialog:destroy(FileSaveDlg),
    State.
restoreMenuItemEvent(_Type, _Id, Frame,  State) ->
    Dialog = wxFileDialog:new(Frame, [{message, "Restore eTodo database from backup"},
                                      {style, ?wxFD_OPEN bor ?wxFD_FILE_MUST_EXIST}]),
    try
        case wxFileDialog:showModal(Dialog) of
            ?wxID_OK ->
                Confirm = wxMessageDialog:new(Frame,
                    "Replace the current database contents with this backup?",
                    [{caption, "Restore database"},
                     {style, ?wxYES_NO bor ?wxNO_DEFAULT bor ?wxICON_WARNING}]),
                Result = try
                    case wxMessageDialog:showModal(Confirm) of
                        ?wxID_YES -> eTodoDB:restoreBackup(wxFileDialog:getPath(Dialog));
                        _ -> cancelled
                    end
                after wxMessageDialog:destroy(Confirm)
                end,
                case Result of
                    cancelled -> State;
                    ok -> checkUndoStatus(eTodoVaultGui:clear(State));
                    {error, Reason} ->
                        Text = case Reason of
                            unsafe_vault -> "This backup conflicts with protected tasks or lists.";
                            incompatible_schema -> "This is not a compatible full eTodo backup.";
                            unreadable_backup -> "Could not read the selected Mnesia backup.";
                            restore_failed -> "The database transaction failed."
                        end,
                        eTodoVaultGui:notify(Frame, Text ++ " No data was restored."),
                        State
                end;
            _ -> State
        end
    after wxFileDialog:destroy(Dialog)
    end.

%%====================================================================
%% Reminder button
%%====================================================================
setReminderButtonEvent(_Type, _Id, _Frame,
                       State = #guiState{activeTodo = {undefined, _}}) ->
    eLog:log(debug, ?MODULE, handle_event, [],
             "Active todo undefined.", ?LINE),
    State;
setReminderButtonEvent(Type, Id, Frame,
                       State = #guiState{timeDlg    = Time,
                                         user       = User,
                                         activeTodo = {ETodo, _Index}}) ->
    case eTodoDB:getReminder(User, ETodo#etodo.uidDB) of
        #alarmCfg{startDate     = StartDate,
                  startTime     = StartTime,
                  recurrence    = Recurrence,
                  execCmd       = Cmd,
                  endDate       = EndDate,
                  emailReminder = EmailReminder} ->
            setReminderData(StartDate, StartTime, EndDate,
                            Cmd, Recurrence, EmailReminder, State);
        _ ->
            setReminderData(undefined, undefined, undefined,
                            undefined, undefined, false, State)
    end,
    State2 = useReminderEvent(Type, Id, Frame, State),
    startDateChangedEvent(State2),
    wxDialog:show(Time),
    State2.

dlgObj(Name, Type, #guiState{timeDlg = Time}) ->
    wxXmlResource:xrcctrl(Time, Name, Type).

setReminderData(StartDate, StartTime, EndDate,
                Cmd, Recurrence, EmailReminder, State) ->
    StartDateObj    = dlgObj("startDate",    wxDatePickerCtrl, State),
    EndDateObj      = dlgObj("endDate",      wxDatePickerCtrl, State),
    RecurrenceObj   = dlgObj("recurrence",   wxRadioBox,       State),
    UseReminderObj  = dlgObj("useReminder",  wxCheckBox,       State),
    UseStartTimeObj = dlgObj("useStartTime", wxCheckBox,       State),
    ExecuteCmdObj   = dlgObj("executeCmd",   wxCheckBox,       State),
    ExecCmdObj      = dlgObj("execCmd",      wxTextCtrl,       State),
    HourObj         = dlgObj("hourSpin",     wxSpinCtrl,       State),
    MinObj          = dlgObj("minSpin",      wxSpinCtrl,       State),
    UseEndDateObj   = dlgObj("useEndDate",   wxCheckBox,       State),
    EmailRemObj     = dlgObj("sendEmailReminder", wxCheckBox,  State),
    setCmd(Cmd, ExecuteCmdObj, ExecCmdObj),
    setDate(StartDate, StartDateObj, UseReminderObj),
    setDate(EndDate,   EndDateObj,   UseEndDateObj),
    setTime(StartTime, HourObj, MinObj, UseStartTimeObj),
    setEmailReminder(EmailReminder, EmailRemObj, State#guiState.user),
    setRecurrence(Recurrence, RecurrenceObj).

setCmd(undefined, ExecuteCmdObj, _ExecCmdObj) ->
    wxCheckBox:setValue(ExecuteCmdObj, false);
setCmd(Cmd, ExecuteCmdObj, ExecCmdObj) ->
    wxCheckBox:setValue(ExecuteCmdObj, true),
    wxTextCtrl:setValue(ExecCmdObj, Cmd).

setTime(undefined, HourObj, MinObj, UseStartTimeObj) ->
    wxCheckBox:setValue(UseStartTimeObj, false),
    wxSpinCtrl:setValue(HourObj, 0),
    wxSpinCtrl:setValue(MinObj,  0);
setTime({HH, MM}, HourObj, MinObj, UseStartTimeObj) ->
    wxCheckBox:setValue(UseStartTimeObj, true),
    wxSpinCtrl:setValue(HourObj, HH),
    wxSpinCtrl:setValue(MinObj,  MM).

getTime(CheckObj, HourObj, MinObj) ->
    case wxCheckBox:isChecked(CheckObj) of
        true ->
            HH = wxSpinCtrl:getValue(HourObj),
            MM = wxSpinCtrl:getValue(MinObj),
            {HH, MM};
        false ->
            undefined
    end.

setDate(undefined, DateObj, Use)  ->
    wxCheckBox:setValue(Use, false),
    wxDatePickerCtrl:setValue(DateObj, date2wxDate(undefined));
setDate(Date, DateObj, Use) ->
    wxCheckBox:setValue(Use, true),
    wxDatePickerCtrl:setValue(DateObj, date2wxDate(Date)).

getDate(CheckObj, DateObj) ->
    case wxCheckBox:isChecked(CheckObj) of
        true ->
            wxDate2Date(wxDatePickerCtrl:getValue(DateObj));
        false ->
            undefined
    end.

setRecurrence(undefined,  Obj)   ->
    wxRadioBox:setSelection(Obj, 0);
setRecurrence(Recurrence, Obj) ->
    Values = [none, time15, time1h, time2h, time4h,
              timeDay, timeWeek, timeMonth, timeYear],
    wxRadioBox:setSelection(Obj, pos(Recurrence, Values)).

setEmailReminder(EmailReminder, EmailRemObj, User) ->
    UserCfg = eTodoDB:readUserCfg(User),
    case UserCfg#userCfg.smtpEnabled of
        true ->
            wxCheckBox:enable(EmailRemObj),
            wxCheckBox:setValue(EmailRemObj, EmailReminder);
        false ->
            wxCheckBox:setValue(EmailRemObj, false),
            wxCheckBox:disable(EmailRemObj)
    end.

getRecurrence(State) ->
    Obj    = dlgObj("recurrence",  wxRadioBox, State),
    Result = wxRadioBox:getSelection(Obj),
    Values = {none, time15, time1h, time2h, time4h,
              timeDay, timeWeek, timeMonth, timeYear},
    element(Result + 1, Values).

reminderOkEvent(_Type, _Id, _Frame,
                State = #guiState{timeDlg    = Time,
                                  user       = User,
                                  activeTodo = {ETodo, _Index}}) ->
    StartDateObj    = dlgObj("startDate",    wxDatePickerCtrl, State),
    EndDateObj      = dlgObj("endDate",      wxDatePickerCtrl, State),
    UseReminderObj  = dlgObj("useReminder",  wxCheckBox,       State),
    UseStartTimeObj = dlgObj("useStartTime", wxCheckBox,       State),
    UseEndDateObj   = dlgObj("useEndDate",   wxCheckBox,       State),
    HourObj         = dlgObj("hourSpin",     wxSpinCtrl,       State),
    MinObj          = dlgObj("minSpin",      wxSpinCtrl,       State),
    EmailRemObj     = dlgObj("sendEmailReminder", wxCheckBox,  State),
    StartDate       = getDate(UseReminderObj, StartDateObj),
    EndDate         = getDate(UseEndDateObj,  EndDateObj),
    StartTime       = getTime(UseStartTimeObj, HourObj, MinObj),
    Recurrence      = getRecurrence(State),
    EmailReminder   = wxCheckBox:isChecked(EmailRemObj),
    eTodoDB:addReminder(#alarmCfg{uid           = ETodo#etodo.uidDB,
                                  userName      = User,
                                  startDate     = StartDate,
                                  startTime     = StartTime,
                                  endDate       = EndDate,
                                  execCmd       = getCmd(State),
                                  recurrence    = Recurrence,
                                  emailReminder = EmailReminder}),
    wxDialog:hide(Time),
    State.

getCmd(State) ->
    ExecuteCmdObj = dlgObj("executeCmd", wxCheckBox, State),
    ExecCmdObj    = dlgObj("execCmd",    wxTextCtrl, State),
    case wxCheckBox:isChecked(ExecuteCmdObj) of
        true ->
            wxTextCtrl:getValue(ExecCmdObj);
        false ->
            undefined
    end.

reminderCancelEvent(_Type, _Id, _Frame,  State = #guiState{timeDlg = Time}) ->
    wxDialog:hide(Time),
    State.

useReminderEvent(_Type, _Id, _Frame, State = #guiState{user = User}) ->
    StartDateObj    = dlgObj("startDate",    wxDatePickerCtrl, State),
    EndDateObj      = dlgObj("endDate",      wxDatePickerCtrl, State),
    UseReminderObj  = dlgObj("useReminder",  wxCheckBox,       State),
    UseEndDateObj   = dlgObj("useEndDate",   wxCheckBox,       State),
    UseStartTimeObj = dlgObj("useStartTime", wxCheckBox,       State),
    ExecuteCmdObj   = dlgObj("executeCmd",   wxCheckBox,       State),
    ExecCmdObj      = dlgObj("execCmd",      wxTextCtrl,       State),
    HourObj         = dlgObj("hourSpin",     wxSpinCtrl,       State),
    MinObj          = dlgObj("minSpin",      wxSpinCtrl,       State),
    RecurrenceObj   = dlgObj("recurrence",   wxRadioBox,       State),
    OKObj           = dlgObj("reminderOk",   wxButton,         State),
    EmailRemObj     = dlgObj("sendEmailReminder", wxCheckBox,  State),
    EmailReminder   = wxCheckBox:isChecked(EmailRemObj),

    case wxCheckBox:isChecked(UseReminderObj) of
        true ->
            wxDatePickerCtrl:enable(StartDateObj),
            wxDatePickerCtrl:enable(EndDateObj),
            wxCheckBox:enable(UseEndDateObj),
            wxCheckBox:enable(UseStartTimeObj),
            wxCheckBox:enable(ExecuteCmdObj),
            setEmailReminder(EmailReminder, EmailRemObj, User),
            wxTextCtrl:enable(ExecCmdObj),
            wxSpinCtrl:enable(HourObj),
            wxSpinCtrl:enable(MinObj),
            wxRadioBox:enable(RecurrenceObj);
        false ->
            wxDatePickerCtrl:disable(StartDateObj),
            wxDatePickerCtrl:disable(EndDateObj),
            wxCheckBox:disable(UseEndDateObj),
            wxCheckBox:disable(ExecuteCmdObj),
            wxCheckBox:disable(EmailRemObj),
            wxTextCtrl:disable(ExecCmdObj),
            wxCheckBox:disable(UseStartTimeObj),
            wxSpinCtrl:disable(HourObj),
            wxSpinCtrl:disable(MinObj),
            wxRadioBox:disable(RecurrenceObj),
            wxButton:enable(OKObj)
    end,
    State.

startDateChangedEvent(State) ->
    StartDateObj = dlgObj("startDate",  wxDatePickerCtrl, State),
    OKObj        = dlgObj("reminderOk", wxButton,         State),
    case wxDate2Date(wxDatePickerCtrl:getValue(StartDateObj)) of
        undefined ->
            wxButton:disable(OKObj);
        _ ->
            wxButton:enable(OKObj)
    end,
    State.

%%====================================================================
%% Composer in the Messages web view.
%%====================================================================
%% Recipients are the checked peers and email users to the left.
sendChatText(MsgText, State = #guiState{user = User}) ->
    Users      = getCheckedItems(obj("userCheckBox",  State)),
    EmailUsers = getCheckedItems(obj("emailCheckBox", State)),
    case {Users, EmailUsers, isEmpty(MsgText)} of
        {_, _, true} ->
            {{error, <<"empty">>}, State};
        {[], [], false} ->
            {{error, <<"no_recipient">>}, State};
        _ ->
            UserCfg  = eTodoDB:readUserCfg(User),
            MsgObj   = obj("msgTextWin", State),
            AllUsers = case UserCfg#userCfg.smtpEnabled of
                           true  -> Users ++ EmailUsers;
                           false -> Users
                       end,
            State2 = appendToPage(MsgObj, msgEntry, User, AllUsers,
                                  eHtml:generateMsg(User, User, AllUsers,
                                                    MsgText), State),
            State3 = sendMsg(Users, MsgText, State2),
            ePluginServer:eSendMsg(User, AllUsers, MsgText),
            {ok, sendEmails(EmailUsers, MsgText, AllUsers, State3)}
    end.

%% Tells the checked peers once per message that the user is writing.
sendTyping(State = #guiState{msgStatusSent = true}) ->
    State;
sendTyping(State = #guiState{user = User}) ->
    case getCheckedItems(obj("userCheckBox", State)) of
        [] ->
            State;
        Users ->
            ePeerEM:sendMsg(User, Users, statusEntry, writing),
            State#guiState{msgStatusSent = true}
    end.

%% Markdown link to a file the user picks, "" if cancelled.
linkFileText(State) ->
    case makeFileLink(State) of
        {ok, File, Url, true} ->
            {"![" ++ File ++ "](" ++ Url ++ ")", State};
        {ok, File, Url, false} ->
            {"[" ++ File ++ "](" ++ Url ++ ")", State};
        _ ->
            {"", State}
    end.

sendMsg([], _MsgText, State) ->
    State;
sendMsg(Users, MsgText, State = #guiState{user = User}) ->
    ePeerEM:sendMsg(User, Users, msgEntry, MsgText),
    State#guiState{msgStatusSent = false}.

sendEmails(EmailUsers, MsgText, AllUsers, State) ->
    ConCfg = eTodoDB:getConnection(State#guiState.user),
    sendEmails(EmailUsers, MsgText, AllUsers, State, ConCfg#conCfg.email, []).

sendEmails(_EmailUsers, _MsgText, _Users, State, undefined, _AccTo) ->
    State;
sendEmails([], MsgText, Users, State=#guiState{user = User}, From, AccTo) ->
    {_, Msg} = eHtml:generateMsg(User, User, Users, MsgText),
    Msg2     = iolist_to_binary(Msg),
    EmailMsg = eMime:constructMail(User, "eTodo message",
                                   From, From, AccTo, Msg2),
    eSMTP:sendMail(From, AccTo, EmailMsg),
    State;
sendEmails([Peer|Rest], MsgText, Users, State, From, AccTo) ->
    ConCfg  = eTodoDB:getConnection(Peer),
    UserCfg = eTodoDB:readUserCfg(State#guiState.user),
    ToAddress = getTo(UserCfg, Peer, ConCfg),
    case ToAddress of
        undefined ->
            sendEmails(Rest, MsgText, Users, State, From, AccTo);
        ToAddress ->
            case (string:str(ToAddress, "@") =/= 0) of
                true ->
                    sendEmails(Rest, MsgText, Users, State, From,
                               [ToAddress|AccTo]);
                false ->
                    sendEmails(Rest, MsgText, Users, State, From, AccTo)
            end
    end.

getTo(_UserCfg, _Peer, #conCfg{email = Email}) when Email =/= undefined ->
    Email;
getTo(#userCfg{ownerCfg = undefined}, _Peer, _ConCfg) ->
    undefined;
getTo(#userCfg{ownerCfg = ExternalUsers}, Peer, _ConCfg) ->
    getPeerEmail(Peer, ExternalUsers).

getPeerEmail(_Peer, []) ->
    undefined;
getPeerEmail(Peer, [PeerInfo|Rest]) ->
    case eTodoUtils:getPeerInfo(PeerInfo) of
        {Peer, Email} ->
            Email;
        _ ->
            getPeerEmail(Peer, Rest)
    end.

isEmpty([]) -> true;
isEmpty([13|Rest]) -> isEmpty(Rest);
isEmpty([10|Rest]) -> isEmpty(Rest);
isEmpty([32|Rest]) -> isEmpty(Rest);
isEmpty([9 |Rest]) -> isEmpty(Rest);
isEmpty(_)         -> false.

%%====================================================================
%% Show right click menu on message window.
%%====================================================================
msgTextWinEvent(_Type, _Id, Frame, State = #guiState{msgMenu = MsgMenu}) ->
    wxWindow:popupMenu(Frame, MsgMenu),
    State.

workLogReportEvent(Event = #wxKey{}, _Id, _Frame, State) ->
    ShiftMod = Event#wxKey.shiftDown,
    CtrlMod  = Event#wxKey.controlDown,
    State#guiState{shiftMod = ShiftMod, ctrlMod = CtrlMod};
workLogReportEvent(_Type, _Id, Frame, State = #guiState{user = User}) ->
    showMenu(User, {row, -1}, Frame, State).

%%====================================================================
%%  Task list event (command_list_item_selected  or
%%                   command_list_item_activated or
%%                   command_list_item_right_click)
%%====================================================================
mainTaskListEvent(command_list_key_down, Code, Id, Frame, State) ->
    case Code of
        314 ->
            backToolEvent(command_list_key_down, Id, Frame, State);
        316 ->
            case hasSubTodo(State) of
                true ->
                    drillDown(State);
                false ->
                    State
            end;
        _ ->
            State
    end;
mainTaskListEvent(command_list_item_selected, Index, _Id, _Frame,
                  State = #guiState{activeTodo = {ActiveTodo, Index}}) ->
    ETodo = getETodoAtIndex(Index, State#guiState.rows),
    case ETodo of
        ActiveTodo ->
            %% Same task has been selected.
            checkStatus(State);
        ETodo ->
            %% A new task has been selected, update GUI.
            updateGui(ETodo, Index, State)
    end;
mainTaskListEvent(command_list_item_selected, Index, _Id, _Frame, State) ->
    ETodo = getETodoAtIndex(Index, State#guiState.rows),
    case State#guiState.activeTodo of
        {ETodo, _}  ->
            %% This happens when we move a task up and down the list.
            checkStatus(State);
        _ ->
            %% A new task has been selected, update GUI.
            eTodo:delayedUpdateGui(ETodo, Index),
            State
    end;
mainTaskListEvent(command_list_item_activated, Index, _Id, _Frame, State) ->
    cancelTimer(State#guiState.delayedUpdate),
    ETodo = getETodoAtIndex(Index, State#guiState.rows),
    State2 = updateGui(ETodo, Index, State),
    drillDown(State2);
mainTaskListEvent(command_list_col_right_click,
                  Col, _Id, Frame, State = #guiState{user    = User,
                                                     columns = Columns}) ->
    {value, {Col, Column}} = lists:keysearch(Col, 1, Columns),
    showMenu(User, Column, Frame, State);
mainTaskListEvent(command_list_item_right_click,
                  Row, _Id, Frame, State = #guiState{user    = User}) ->
    showMenu(User, {row, Row}, Frame, State).

drillDown(State = #guiState{activeTodo = {ETodo, _Ind}, drillDown = []}) ->
    Back    = xrcId("backTool"),
    ToolBar = State#guiState.toolBar,
    wxToolBar:enableTool(ToolBar, Back, true),
    State2 = State#guiState{drillDown     = [ETodo#etodo.uidDB],
                            drillFromList = getTaskList(State)},
    State3 = updateTodoWindow(State2#guiState{activeTodo = {undefined, -1}}),
    focusAndSelect(State3);

drillDown(State = #guiState{activeTodo = {ETodo, _Index},
                            drillDown  = DrillDown}) ->
    Back    = xrcId("backTool"),
    ToolBar = State#guiState.toolBar,
    wxToolBar:enableTool(ToolBar, Back, true),
    State2 = State#guiState{drillDown = [ETodo#etodo.uidDB|DrillDown]},
    State3 = updateTodoWindow(State2#guiState{activeTodo = {undefined, -1}}),
    focusAndSelect(State3).

hasSubTodo(State) ->
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),
    case findSelected(TodoList) of
        Index when Index >= 0 ->
            ETodo = getETodoAtIndex(Index, State#guiState.rows),
            ETodo#etodo.hasSubTodo;
        _ ->
            false
    end.

%%====================================================================
%% Timer callbacks
%%====================================================================

timerOkEvent(_Type, _Id, _Frame, State = #guiState{timerDlg = TimerDlg,
                                                   timerRef = OldTimerRef,
                                                   user     = User}) ->
    Obj1 = wxXmlResource:xrcctrl(TimerDlg, "hourTimer",      wxSpinCtrl),
    Obj2 = wxXmlResource:xrcctrl(TimerDlg, "minTimer",       wxSpinCtrl),
    Obj3 = wxXmlResource:xrcctrl(TimerDlg, "secTimer",       wxSpinCtrl),
    Obj4 = wxXmlResource:xrcctrl(TimerDlg, "executeTimCmd",  wxCheckBox),
    Obj5 = wxXmlResource:xrcctrl(TimerDlg, "execTimCmd",     wxTextCtrl),
    Obj6 = wxXmlResource:xrcctrl(TimerDlg, "timerDesc",      wxTextCtrl),
    Obj7 = wxXmlResource:xrcctrl(TimerDlg, "teamPom",        wxCheckBox),

    Hours   = wxSpinCtrl:getValue(Obj1),
    Minutes = wxSpinCtrl:getValue(Obj2),
    Seconds = wxSpinCtrl:getValue(Obj3),

    MSeconds = ((Hours * 3600) + (Minutes * 60) + Seconds) * 1000,
    MsgTxt   = wxTextCtrl:getValue(Obj6),
    Obj      = {Obj1, Obj2, Obj3, Obj7},
    Message =
        case wxCheckBox:isChecked(Obj4) of
            true ->
                {timerEnded, MsgTxt, wxTextCtrl:getValue(Obj5), Obj};
            false ->
                {timerEnded, MsgTxt, Obj}
        end,

    TimerRef = erlang:send_after(MSeconds, self(), Message),

    if OldTimerRef =/= undefined -> ePluginServer:eTimerStopped(User);
       true ->
            UserCfg1 = eTodoDB:readUserCfg(User),
            UserCfg2 = UserCfg1#userCfg{lastTimer = {Hours, Minutes, Seconds}},
            eTodoDB:saveUserCfg(UserCfg2)
    end,

    ePluginServer:eTimerStarted(User, MsgTxt, Hours, Minutes, Seconds),
    eTodoStatus:set_timer(User, TimerRef, MsgTxt),

    wxDialog:hide(TimerDlg),
    cancelTimer(OldTimerRef),
    State#guiState{timerRef = TimerRef, timerDlgOpen = false}.

timerCancelEvent(_Type, _Id, _Frame, State = #guiState{timerDlg = TimerDlg,
                                                       timerRef = TimerRef,
                                                       user     = User}) ->
    wxDialog:hide(TimerDlg),
    cancelTimer(TimerRef),

    ePluginServer:eTimerStopped(User),
    eTodoStatus:clear_timer(User),

    State#guiState{timerRef = undefined, timerDlgOpen = false}.

timerToolEvent(_Type, _Id, _Frame, State = #guiState{timerDlg = TimerDlg,
                                                     timerRef = undefined,
                                                     user     = User}) ->
    Obj1 = wxXmlResource:xrcctrl(TimerDlg, "hourTimer", wxSpinCtrl),
    Obj2 = wxXmlResource:xrcctrl(TimerDlg, "minTimer",  wxSpinCtrl),
    Obj3 = wxXmlResource:xrcctrl(TimerDlg, "secTimer",  wxSpinCtrl),
    Obj4 = wxXmlResource:xrcctrl(TimerDlg, "teamPom",   wxCheckBox),

    UserCfg = eTodoDB:readUserCfg(User),
    {Hours, Minutes, Seconds} = default(UserCfg#userCfg.lastTimer, {0, 25, 0}),

    wxSpinCtrl:setValue(Obj1, Hours),
    wxSpinCtrl:setValue(Obj2, Minutes),
    wxSpinCtrl:setValue(Obj3, Seconds),

    wxDialog:show(TimerDlg),

    self()!{setPomodoroClock, Obj1, Obj2, Obj3, Obj4},
    State#guiState{timerDlgOpen = true};
timerToolEvent(_Type, _Id, _Frame, State = #guiState{timerDlg = TimerDlg,
                                                     timerRef = TimerRef}) ->
    Obj1 = wxXmlResource:xrcctrl(TimerDlg, "hourTimer", wxSpinCtrl),
    Obj2 = wxXmlResource:xrcctrl(TimerDlg, "minTimer",  wxSpinCtrl),
    Obj3 = wxXmlResource:xrcctrl(TimerDlg, "secTimer",  wxSpinCtrl),
    Obj4 = wxXmlResource:xrcctrl(TimerDlg, "teamPom",   wxCheckBox),

    MSeconds = erlang:read_timer(TimerRef),

    Hours    = (MSeconds div (3600*1000)),
    Minutes  = (MSeconds div (60*1000)) - Hours * 60,
    Seconds  = (MSeconds div 1000) - Hours * 3600 - Minutes * 60,

    wxSpinCtrl:setValue(Obj1, Hours),
    wxSpinCtrl:setValue(Obj2, Minutes),
    wxSpinCtrl:setValue(Obj3, Seconds),

    wxDialog:show(TimerDlg),

    self()!{setPomodoroClock, Obj1, Obj2, Obj3, Obj4},
    State#guiState{timerDlgOpen = true}.

%%====================================================================
%% Toggle filter messages
%%====================================================================
toggleFilterMenuItemEvent(_Type, _Id, _Frame,
                          State  = #guiState{msgCfgDlg = Settings, user = User}) ->
    UseFilter = wxXmlResource:xrcctrl(Settings, "filterMsgCBox",  wxCheckBox),
    IsChecked = wxCheckBox:isChecked(UseFilter),
    wxCheckBox:setValue(UseFilter, not IsChecked),
    setMsgFilter(State, not IsChecked, Settings, User).

%%====================================================================
%% Show or hide the task details
%%====================================================================
toggleDetailsMenuItemEvent(_Type, _Id, Frame,
                           State = #guiState{menuBar = MenuBar,
                                             user    = User}) ->
    Show    = wxMenuBar:isChecked(MenuBar, xrcId("toggleDetailsMenuItem")),
    eGuiFunctions:showTaskDetails(Show, Frame),
    saveTaskDetailsPreference(User, MenuBar),
    State.

detailsOnRightMenuItemEvent(_Type, _Id, Frame,
                            State = #guiState{menuBar = MenuBar, user = User}) ->
    Right = wxMenuBar:isChecked(MenuBar, xrcId("detailsOnRightMenuItem")),
    eGuiFunctions:setTaskDetailsPosition(Right, Frame),
    saveTaskDetailsPreference(User, MenuBar),
    State.

saveTaskDetailsPreference(User, MenuBar) ->
    Show = wxMenuBar:isChecked(MenuBar, xrcId("toggleDetailsMenuItem")),
    Right = wxMenuBar:isChecked(MenuBar, xrcId("detailsOnRightMenuItem")),
    UserCfg = eTodoDB:readUserCfg(User),
    eTodoDB:saveUserCfg(
      UserCfg#userCfg{splitterMain = eGuiFunctions:taskDetailsPreference(Show, Right)}).

openTaskDetailsMenuItemEvent(_Type, _Id, Frame,
                             State) ->
    case get(taskDetailsDialog) of
        undefined ->
            openTaskDetailsDialog(Frame, State);
        _Dialog ->
            taskDetailsDialogCloseEvent(undefined, undefined, Frame, State)
    end.

openTaskDetailsDialog(Frame, State) ->
    Dialog = wxDialog:new(Frame, -1, "Task Details",
                          [{style, ?wxDEFAULT_DIALOG_STYLE bor ?wxRESIZE_BORDER}]),
    MenuBar = wxFrame:getMenuBar(Frame),
    Right = wxMenuBar:isChecked(MenuBar, xrcId("detailsOnRightMenuItem")),
    case Right of
        true ->
            eGuiFunctions:setTaskDetailsPosition(false, Frame),
            wxMenuBar:check(MenuBar, xrcId("detailsOnRightMenuItem"), true);
        false -> ok
    end,
    %% Cache descendants before moving their parent out of the main frame.
    _ = obj("descAreaPreview", State),
    _ = obj("commentAreaPreview", State),
    Panel = obj("taskEditPanel", State),
    Parent = obj("taskSplitPanel", State),
    ParentSizer = wxWindow:getSizer(Parent),
    wxSizer:detach(ParentSizer, Panel),
    wxWindow:reparent(Panel, Dialog),
    wxWindow:show(Panel, [{show, true}]),
    DialogSizer = wxBoxSizer:new(?wxVERTICAL),
    wxSizer:add(DialogSizer, Panel, [{proportion, 1}, {flag, ?wxEXPAND}]),
    wxWindow:setSizer(Dialog, DialogSizer),
    wxDialog:setSize(Dialog, {1000, 750}),
    wxDialog:connect(Dialog, close_window),
    connectTaskDetailsEvents(Dialog),
    put(taskDetailsDialog, Dialog),
    wxMenuBar:enable(wxFrame:getMenuBar(Frame),
                     xrcId("toggleDetailsMenuItem"), false),
    wxMenuBar:enable(wxFrame:getMenuBar(Frame),
                     xrcId("detailsOnRightMenuItem"), false),
    wxDialog:show(Dialog),
    wxWindow:layout(Dialog),
    wxWindow:layout(Parent),
    refreshDescriptionPreview(State),
    refreshCommentPreview(State),
    State.

connectTaskDetailsEvents(Dialog) ->
    Events = [
        {command_choice_selected, ["statusChoice", "priorityChoice", "ownerChoice"]},
        {date_changed, ["dueDatePicker"]},
        {command_checkbox_clicked, ["dueDateUsed"]},
        {stc_change, ["descriptionAreaSTC", "commentAreaSTC"]},
        {command_button_clicked, ["setReminderButton", "commentButton",
                                  "sendTaskButton", "addOwnerButton",
                                  "shareButton", "addListButton", "logWorkButton"]},
        {command_notebook_page_changed, ["descNotebook", "commentNotebook"]},
        {command_spinctrl_updated, ["progressInfo"]},
        {context_menu, ["sendTaskButton"]}
    ],
    [wxDialog:connect(Dialog, Event, [{id, xrcId(Name)}])
     || {Event, Names} <- Events, Name <- Names],
    ok.

taskDetailsDialogCloseEvent(_Type, _Id, Frame,
                            State) ->
    Dialog = get(taskDetailsDialog),
    Panel = obj("taskEditPanel", State),
    Parent = obj("taskSplitPanel", State),
    ParentSizer = wxWindow:getSizer(Parent),
    DialogSizer = wxWindow:getSizer(Dialog),
    wxSizer:detach(DialogSizer, Panel),
    wxWindow:reparent(Panel, Parent),
    Right = wxMenuBar:isChecked(wxFrame:getMenuBar(Frame),
                                xrcId("detailsOnRightMenuItem")),
    Proportion = case Right of true -> 1; false -> 0 end,
    wxSizer:add(ParentSizer, Panel, [{proportion, Proportion}, {flag, ?wxEXPAND}]),
    case Right of
        true -> eGuiFunctions:setTaskDetailsPosition(true, Frame);
        false -> ok
    end,
    Show = wxMenuBar:isChecked(wxFrame:getMenuBar(Frame),
                               xrcId("toggleDetailsMenuItem")),
    wxMenuBar:enable(wxFrame:getMenuBar(Frame),
                     xrcId("toggleDetailsMenuItem"), true),
    wxMenuBar:enable(wxFrame:getMenuBar(Frame),
                     xrcId("detailsOnRightMenuItem"), true),
    eGuiFunctions:showTaskDetails(Show, Frame),
    wxWindow:layout(Parent),
    wxWindow:destroy(Dialog),
    erase(taskDetailsDialog),
    State.

%%====================================================================
%% Toolbar Create new task at top of task list
%%====================================================================
todoUpToolEvent(_Type, _Id, _Frame, State = #guiState{user    = User,
                                                      columns = Columns}) ->
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),
    Todo     = #todo{uid = makeRef(), createTime = {date(), time()}},
    eTodoDB:insertTodo(#userInfo{userName = User,
                                 uid      = Todo#todo.uid,
                                 row      = 0,
                                 parent   = TaskList}, Todo),
    ETodo   = makeETodo(Todo, User, Columns),
    State2  = addTodo(TodoList, ETodo, 0, State),
    State3  = updateGui(ETodo, 0, State2),
    State4  = focusAndSelect(0, State3),
    DescObj = obj("descriptionAreaSTC", State4),
    wxStyledTextCtrl:setFocus(DescObj),
    State4.

%%====================================================================
%% Toolbar Create new task at bottom of task list
%%====================================================================
addTaskMenuEvent(Type, Id, Frame, State) ->
    todoDownToolEvent(Type, Id, Frame, State).

addTaskInboxMenuEvent(_Type, _Id, _Frame,
                      State = #guiState{user = User, columns = Columns}) ->
    TaskList  = getTaskList(State),
    TodoList  = getTodoList(TaskList, State),
    Row       = wxListCtrl:getItemCount(TodoList),
    Todo      = #todo{uid = makeRef(), createTime = {date(), time()}},

    eTodoDB:addTodo(#userInfo{userName = User,
                              uid      = Todo#todo.uid,
                              row      = eTodoDB:getRow(User, ?defTaskList),
                              parent   = ?defTaskList}, Todo),
    ETodo   = makeETodo(Todo, User, Columns),
    State2  = addTodo(TodoList, ETodo, Row, State),
    State3  = updateGui(ETodo, Row, State2),
    State4  = focusAndSelect(Row, State3),
    DescObj = obj("descriptionAreaSTC", State4),
    wxStyledTextCtrl:setFocus(DescObj),
    State4.

todoDownToolEvent(_Type, _Id, _Frame, State = #guiState{user    = User,
                                                        columns = Columns}) ->
    TaskList  = getTaskList(State),
    TodoList  = getTodoList(TaskList, State),
    Row       = wxListCtrl:getItemCount(TodoList),
    Todo      = #todo{uid = makeRef(), createTime = {date(), time()}},
    eTodoDB:addTodo(#userInfo{userName = User,
                              uid      = Todo#todo.uid,
                              row      = eTodoDB:getRow(User, TaskList),
                              parent   = TaskList}, Todo),
    ETodo   = makeETodo(Todo, User, Columns),
    State2  = addTodo(TodoList, ETodo, Row, State),
    State3  = updateGui(ETodo, Row, State2),
    State4  = focusAndSelect(Row, State3),
    DescObj = obj("descriptionAreaSTC", State3),
    wxStyledTextCtrl:setFocus(DescObj),
    State4.

%%====================================================================
%% Toolbar delete button
%%====================================================================
deleteMenuEvent(_Type, _Id, _Frame, State) ->
    doDelete(State).

deleteToolEvent(_Type, _Id, _Frame, State) ->
    doDelete(State).

doDelete(State = #guiState{user = User}) ->
    TaskList  = getTaskList(State),
    TodoList  = getTodoList(TaskList, State),
    case findSelected(TodoList) of
        Index when Index >= 0 ->
            ETodo = getETodoAtIndex(Index, State#guiState.rows),

            %% Remove from GUI
            wxListCtrl:deleteItem(TodoList, Index),

            %% Remove from internal data structure.
            Rows2  = eRows:deleteRow(ETodo#etodo.uidDB, State#guiState.rows),
            State2 = State#guiState{rows = Rows2},

            %% Remove task from database.
            eTodoDB:delTodo(ETodo#etodo.uidDB, User),

            %% Select correct task
            State3 = deleteAndUpdate(Index, TodoList, State2),

            focusAndSelect(Index, State3#guiState{activeTodo = {undefined, -1}});
        _ ->
            focusAndSelect(0, State)
    end.

findSelected(TodoList) ->
    wxListCtrl:getNextItem(TodoList, -1, [{state, ?wxLIST_STATE_SELECTED}]).

%%====================================================================
%% Event to trigger gui save
%%====================================================================
dueDatePickerEvent(_Type, _Id, _Frame, State) ->
    State.

dueDateUsedEvent(_Type, _Id, _Frame, State) ->
    State.

priorityChoiceEvent(_Type, _Id, _Frame, State) ->
    State.

statusChoiceEvent(_Type, _Id, _Frame, State) ->
    State.

commentAreaSTCEvent(_Type, _Id, _Frame, State) ->
    State.

descriptionAreaSTCEvent(_Type, _Id, _Frame, State) ->
    State.

ownerChoiceEvent(_Type, _Id, _Frame, State) ->
    State.

progressInfoEvent(_Type, _Id, _Frame, State) ->
    State.

taskListChoiceEvent(_Type, _Id, _Frame, State = #guiState{user = User}) ->
    Back    = xrcId("backTool"),
    ToolBar = State#guiState.toolBar,
    wxToolBar:enableTool(ToolBar, Back, false),
    State2 =
        case getTaskList(State#guiState{drillDown = []}) of
            ?subTaskList ++ _ ->
                updateTodoWindow(State#guiState{activeTodo = {undefined, -1}});
            TaskList ->
                UserCfg = eTodoDB:readUserCfg(User),
                eTodoDB:saveUserCfg(UserCfg#userCfg{lastTaskList = TaskList}),
                Unlocked = eTodoVaultGui:open_list(State#guiState{
                                      activeTodo = {undefined, -1}, drillDown = []}),
                eTodoVaultGui:clear(Unlocked)
        end,
    focusAndSelect(State2).

%%====================================================================
%% Share task with users.
%%====================================================================
shareButtonEvent(_Type, _Id, _Frame,
                 State = #guiState{usersDlg   = Users,
                                   activeTodo = {ETodo, _},
                                   user       = User}) ->
    Obj = wxXmlResource:xrcctrl(Users, "userCheckListBox", wxCheckListBox),
    wxCheckListBox:clear(Obj),
    #userCfg{ownerCfg = OwnerCfg} = eTodoDB:readUserCfg(User),
    PeerList = eTodoDB:getUsers() ++ default(OwnerCfg, []),
    [wxCheckListBox:append(Obj, Peer) || Peer <- PeerList],
    checkItemsInList(Obj, default(ETodo#etodo.sharedWithDB, [User])),
    wxDialog:show(Users),
    State.

userOkEvent(_Type, _Id, _Frame,
            State = #guiState{user       = User,
                              usersDlg   = Users,
                              activeTodo = {ETodo, Index}}) ->
    wxDialog:hide(Users),
    Obj      = wxXmlResource:xrcctrl(Users, "userCheckListBox", wxCheckListBox),
    UserList = getCheckedItems(Obj),
    ETodo2   = ETodo#etodo{sharedWithDB = UserList,
                           sharedWith   = makeUserStr(UserList)},
    updateTodoInDB(User, ETodo2),
    SharedObj = obj("sharedWithText", State),
    wxStaticText:setLabel(SharedObj, ETodo2#etodo.sharedWith),
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),
    updateTodo(TodoList, ETodo2, Index, State).

userCancelEvent(_Type, _Id, _Frame, State = #guiState{usersDlg = Users}) ->
    wxDialog:hide(Users),
    State.

userCheckBoxEvent(command_checklistbox_toggled, _Id, _Frame,
                  State  = #guiState{msgCfgDlg = Settings, user = User}) ->
    eTodoPush:notify(User, <<"recipients">>),
    UseFilter = wxXmlResource:xrcctrl(Settings,  "filterMsgCBox",  wxCheckBox),
    IsChecked = wxCheckBox:isChecked(UseFilter),

    case IsChecked of
        true ->
            setMsgFilter(State, IsChecked, Settings, User);
        false ->
            State
    end;
userCheckBoxEvent(_Type, _Id, _Frame, State) ->
    setPeerStatusIfNeeded(State).

emailCheckBoxEvent(right_down, Id, Frame, State) ->
    addOwnerButtonEvent(right_down, Id, Frame, State);
emailCheckBoxEvent(command_checklistbox_toggled, _Id, _Frame,
                   State  = #guiState{msgCfgDlg = Settings, user = User}) ->
    eTodoPush:notify(User, <<"recipients">>),
    UseFilter = wxXmlResource:xrcctrl(Settings,  "filterMsgCBox",  wxCheckBox),
    IsChecked = wxCheckBox:isChecked(UseFilter),

    case IsChecked of
        true ->
            setMsgFilter(State, IsChecked, Settings, User);
        false ->
            State
    end;
emailCheckBoxEvent(_Type, _Id, _Frame, State) ->
    setPeerStatusIfNeeded(State).

setMsgFilter(State, IsChecked, Settings, User) ->
    Obj1 = obj("userCheckBox",  State),
    Obj2 = obj("emailCheckBox", State),

    UserChoice = wxXmlResource:xrcctrl(Settings, "msgAgentChoice", wxCheckListBox),

    Checked1   = eGuiFunctions:getCheckedItems(UserChoice),
    Checked2   = eGuiFunctions:getCheckedItems(Obj1),
    Checked3   = eGuiFunctions:getCheckedItems(Obj2),
    Checked    = Checked1 ++ Checked2 ++ Checked3,

    Cfg = {IsChecked, Checked},
    updateMsgWindow(State#guiState{msgCfg = Cfg}, User).

userStatusChoiceEvent(_Type, _Id, _Frame, State) ->
    userStatusUpdate(State).

userStatusMsgEvent(_Type, _Id, _Frame, State) ->
    userStatusUpdate(State).

%%====================================================================
%% Manage bookmarks
%%====================================================================
addBookmarkButtonEvent(_Type, _Id, _Frame,
                       State = #guiState{manBookmDlg = Manage,
                                         bookmCfg    = BookmCfg}) ->
    Obj = wxXmlResource:xrcctrl(Manage, "manageBookmarkBox", wxListBox),
    wxListBox:clear(Obj),
    [wxListBox:append(Obj, Bookm) || {Bookm, _Cfg} <- default(BookmCfg, [])],
    wxDialog:setSize(Manage, {250, 250}),
    wxDialog:show(Manage),
    State#guiState{bookmCfg = default(BookmCfg, [])}.

createBookmarkButtonEvent(_Type, _Id, _Frame,
                          State = #guiState{manBookmDlg = Manage,
                                            filter      = Filter,
                                            searchCfg   = SearchCfg,
                                            bookmCfg    = BookmCfg}) ->
    Obj1  = wxXmlResource:xrcctrl(Manage, "manageBookmarkBox", wxListBox),
    Obj2  = wxXmlResource:xrcctrl(Manage, "createBookmarkTxt", wxTextCtrl),
    Bookm = getItems(Obj1),
    NewBookm = wxTextCtrl:getValue(Obj2),
    wxTextCtrl:setValue(Obj2, ""),
    case NewBookm of
        "" ->
            State;
        NewBookm ->
            case lists:member(NewBookm, Bookm) of
                false ->
                    wxListBox:append(Obj1, NewBookm),
                    TaskList = getTaskList(State),
                    SearchText = wxComboBox:getValue(obj("searchText", State)),
                    NewBookmark = {NewBookm, {TaskList, Filter,
                                              SearchCfg, SearchText}},
                    State#guiState{bookmCfg = [NewBookmark|BookmCfg]};
                true ->
                    State
            end
    end.

manageBookmarkOkEvent(_Type, _Id, _Frame,
                      State = #guiState{manBookmDlg = Manage,
                                        user        = User,
                                        bookmCfg    = BookmCfg}) ->
    UserCfg  = eTodoDB:readUserCfg(User),
    UserCfg2 = UserCfg#userCfg{bookmCfg = default(BookmCfg, [])},
    eTodoDB:saveUserCfg(UserCfg2),
    wxDialog:hide(Manage),
    State.

updateBookmarkButtonEvent(_Type, _Id, _Frame,
                          State = #guiState{manBookmDlg = Manage,
                                            bookmCfg    = BookmCfg}) ->
    Obj  = wxXmlResource:xrcctrl(Manage, "manageBookmarkBox", wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createBookmarkTxt", wxTextCtrl),
    {_, [Index]} = wxListBox:getSelections(Obj),
    OldValue = listBoxGet(Obj, Index),
    NewValue = wxTextCtrl:getValue(Obj2),
    wxListBox:setString(Obj, Index, NewValue),
    wxTextCtrl:setValue(Obj2, ""),
    NewName = fun({Name, Cfg}) -> case Name of
                                      OldValue ->
                                          {NewValue, Cfg};
                                      Else ->
                                          {Else, Cfg}
                                  end
              end,
    State#guiState{bookmCfg = lists:map(NewName, BookmCfg)}.


removeBookmarkButtonEvent(_Type, _Id, _Frame,
                          State = #guiState{manBookmDlg = Manage,
                                            bookmCfg    = BookmCfg}) ->
    Obj  = wxXmlResource:xrcctrl(Manage, "manageBookmarkBox", wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createBookmarkTxt", wxTextCtrl),
    case wxListBox:getSelections(Obj) of
        {_, [Index]} ->
            ValueToRemove = listBoxGet(Obj, Index),
            BookmCfg2 = lists:keydelete(ValueToRemove, 1, BookmCfg),
            wxListBox:delete(Obj, Index),
            wxTextCtrl:setValue(Obj2, ""),
            State#guiState{bookmCfg = BookmCfg2};
        _ ->
            State
    end.

manageBookmarkCancelEvent(_Type, _Id, _Frame,
                          State = #guiState{manBookmDlg = Manage,
                                            user        = User}) ->
    wxDialog:hide(Manage),
    UserCfg  = eTodoDB:readUserCfg(User),
    State#guiState{bookmCfg = default(UserCfg#userCfg.bookmCfg, [])}.

%%====================================================================
%% Sort columns.
%%====================================================================
sortColumnsOkEvent(_Type, _Id, _Frame,
                   State = #guiState{sortColsDlg = SortCols,
                                     user        = User}) ->
    Obj  = wxXmlResource:xrcctrl(SortCols, "sortColumnsBox", wxListBox),
    updateOrder(User, getItems(Obj)),
    wxDialog:hide(SortCols),
    Columns  = eTodoDB:getColumns(User),
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),
    wxListCtrl:clearAll(TodoList),
    [wxListCtrl:deleteColumn(TodoList, Col) || {Col, _Desc} <- Columns],
    [wxListCtrl:insertColumn(TodoList, Col, Desc) || {Col, Desc} <- Columns],
    State2 = updateTodoWindow(State#guiState{columns = Columns}),
    [setColumnWidth(TodoList, User, Col, Desc) || {Col, Desc} <- Columns],
    State2.

updateOrder(User, Items) ->
    updateOrder(User, Items, 0).

updateOrder(_User, [], _Order) ->
    ok;
updateOrder(User, [Item|Rest], Order) ->
    eTodoDB:saveListCfg(User, taskInternal(Item), order, Order),
    updateOrder(User, Rest, Order + 1).

sortColumnsCancelEvent(_Type, _Id, _Frame,
                       State = #guiState{sortColsDlg = SortCols}) ->
    wxDialog:hide(SortCols),
    State.

moveColUpButtonEvent(Type, Id, Frame,
                     State = #guiState{sortColsDlg = SortCols}) ->
    Obj  = wxXmlResource:xrcctrl(SortCols, "sortColumnsBox", wxListBox),
    {_, [Index]} = wxListBox:getSelections(Obj),
    MovedCol1 = listBoxGet(Obj, Index),
    MovedCol2 = listBoxGet(Obj, Index - 1),
    wxListBox:setString(Obj, Index, MovedCol2),
    wxListBox:setString(Obj, Index - 1, MovedCol1),
    wxListBox:select(Obj, Index - 1),
    sortColumnsBoxEvent(Type, Id, Frame, State).

moveColDownButtonEvent(Type, Id, Frame,
                       State = #guiState{sortColsDlg = SortCols}) ->
    Obj  = wxXmlResource:xrcctrl(SortCols, "sortColumnsBox", wxListBox),
    {_, [Index]} = wxListBox:getSelections(Obj),
    MovedCol1 = listBoxGet(Obj, Index),
    MovedCol2 = listBoxGet(Obj, Index + 1),
    wxListBox:setString(Obj, Index, MovedCol2),
    wxListBox:setString(Obj, Index + 1, MovedCol1),
    wxListBox:select(Obj, Index + 1),
    sortColumnsBoxEvent(Type, Id, Frame, State).

sortColumnsBoxEvent(_Type, _Id, _Frame,
                    State = #guiState{sortColsDlg = SortCols}) ->
    Obj  = wxXmlResource:xrcctrl(SortCols, "sortColumnsBox",    wxListBox),
    Obj2 = wxXmlResource:xrcctrl(SortCols, "moveColUpButton",   wxButton),
    Obj3 = wxXmlResource:xrcctrl(SortCols, "moveColDownButton", wxButton),
    Num  = wxListBox:getCount(Obj),
    case wxListBox:getSelections(Obj) of
        {_, [0]} when Num == 0 ->
            wxButton:disable(Obj2),
            wxButton:disable(Obj3);
        {_, [0]} when Num > 0 ->
            wxButton:disable(Obj2),
            wxButton:enable(Obj3);
        {_, [Index]} when Index < (Num - 1) ->
            wxButton:enable(Obj2),
            wxButton:enable(Obj3);
        {_, [Index]} when Index == (Num - 1) ->
            wxButton:enable(Obj2),
            wxButton:disable(Obj3);
        _ ->
            wxButton:disable(Obj2),
            wxButton:disable(Obj3)
    end,
    State.

%%====================================================================
%% Link file
%%====================================================================
makeFileLink(State = #guiState{user = User}) ->
    case eTodoMist:web_base_url(User) of
        undefined ->
            eTodo:systemEntry(system, "Failed to link file, "
                              "web server not running"),
            error;
        _Base ->
            case getFileToLink(State) of
                {?wxID_OK, Path, File} ->
                    {ok, Bin} = file:read_file(Path),
                    storeLinkedFile(User, File, Bin);
                _ ->
                    error
            end
    end.

%% Stores a gzipped copy of a file and returns the web link to it.
storeLinkedFile(User, File, Bin) ->
    case eTodoMist:web_base_url(User) of
        undefined ->
            error;
        Base ->
            Reference = binary_to_list(
                          binary:encode_hex(
                            crypto:strong_rand_bytes(16), lowercase)),
            Stored = filename:join([eTodoUtils:getUserCfgDir(),
                                    "linkedFiles",
                                    Reference ++ "_" ++ File]),
            filelib:ensure_dir(Stored),
            file:write_file(Stored, zlib:gzip(Bin)),
            Url = Base ++ "/file?filename=" ++ uri_string:quote(File) ++
                "&reference=" ++ Reference,
            Inline = eTodoUtils:getDisposition(
                       eTodoUtils:mime_type(File), File) =:= "inline",
            {ok, File, Url, Inline}
    end.

getFileToLink(#guiState{frame = Frame, updateFile = undefined}) ->
    FileDlg = wxFileDialog:new(Frame, [{message, "Select file to link"}]),
    Result  = wxDialog:showModal(FileDlg),
    {Result,
     wxFileDialog:getPath(FileDlg),
     wxFileDialog:getFilename(FileDlg)};
getFileToLink(#guiState{updateFile = FileName}) ->
    {?wxID_OK, FileName, filename:basename(FileName)}.

%%====================================================================
%% Manage task owners.
%%====================================================================
addOwnerButtonEvent(_Type, _Id, _Frame,
                    State = #guiState{manExternalDlg = Manage,
                                      user        = User}) ->
    Obj = wxXmlResource:xrcctrl(Manage, "manageExternalBox", wxListBox),
    #userCfg{ownerCfg = OwnerCfg} = eTodoDB:readUserCfg(User),
    wxListBox:clear(Obj),
    [wxListBox:append(Obj, Owner) || Owner <- default(OwnerCfg, [])],
    wxDialog:setSize(Manage, {400, 300}),
    wxDialog:show(Manage),
    State.

createExternalButtonEvent(_Type, _Id, _Frame,
                       State = #guiState{manExternalDlg = Manage}) ->
    Obj1 = wxXmlResource:xrcctrl(Manage, "manageExternalBox",   wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createExternalTxt",   wxTextCtrl),
    Obj3 = wxXmlResource:xrcctrl(Manage, "createExternalEmail", wxTextCtrl),

    Owns = getItems(Obj1),
    NewOwner = wxTextCtrl:getValue(Obj2),
    NewEmail = wxTextCtrl:getValue(Obj3),
    IllegalChar = eTodoUtils:containsIllegalChars(NewOwner ++ NewEmail),
    case NewOwner of
        "" ->
            State;
        NewOwner ->
            case {lists:member(NewOwner, Owns), IllegalChar} of
                {false, false} ->
                    wxTextCtrl:setValue(Obj2, ""),
                    wxTextCtrl:setValue(Obj3, ""),
                    wxListBox:append(Obj1, NewOwner ++ "<" ++ NewEmail ++ ">"),
                    State;
                _ ->
                    State
            end
    end.


removeExternalButtonEvent(_Type, _Id, _Frame,
                       State = #guiState{manExternalDlg = Manage}) ->
    Obj  = wxXmlResource:xrcctrl(Manage, "manageExternalBox",   wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createExternalTxt",   wxTextCtrl),
    Obj3 = wxXmlResource:xrcctrl(Manage, "createExternalEmail", wxTextCtrl),
    case wxListBox:getSelections(Obj) of
        {_, [Index]} ->
            wxListBox:delete(Obj, Index),
            wxTextCtrl:setValue(Obj2, ""),
            wxTextCtrl:setValue(Obj3, "");
        _ ->
            ok
    end,
    State.

updateExternalButtonEvent(_Type, _Id, _Frame,
                       State = #guiState{manExternalDlg = Manage}) ->
    Obj  = wxXmlResource:xrcctrl(Manage, "manageExternalBox",   wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createExternalTxt",   wxTextCtrl),
    Obj3 = wxXmlResource:xrcctrl(Manage, "createExternalEmail", wxTextCtrl),
    {_, [Index]} = wxListBox:getSelections(Obj),
    NewValue    = wxTextCtrl:getValue(Obj2),
    NewEmail    = wxTextCtrl:getValue(Obj3),
    IllegalChar = eTodoUtils:containsIllegalChars(NewValue ++ NewEmail),
    case IllegalChar of
        false ->
            wxListBox:setString(Obj, Index, NewValue ++ "<" ++ NewEmail ++ ">"),
            wxTextCtrl:setValue(Obj2, ""),
            wxTextCtrl:setValue(Obj3, "");
        true ->
            ok
    end,
    State.

manageBookmarkBoxEvent(_Type, _Id, _Frame,
                       State = #guiState{manBookmDlg = Manage}) ->
    Obj  = wxXmlResource:xrcctrl(Manage, "manageBookmarkBox",    wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createBookmarkTxt",    wxTextCtrl),
    Obj3 = wxXmlResource:xrcctrl(Manage, "updateBookmarkButton", wxButton),
    case wxListBox:getSelections(Obj) of
        {_, [Index]} ->
            Value = listBoxGet(Obj, Index),
            wxTextCtrl:setValue(Obj2, Value),
            wxButton:enable(Obj3);
        _ ->
            wxButton:disable(Obj3)
    end,
    State.

manageExternalBoxEvent(_Type, _Id, _Frame,
                    State = #guiState{manExternalDlg = Manage}) ->
    Obj  = wxXmlResource:xrcctrl(Manage, "manageExternalBox",    wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createExternalTxt",    wxTextCtrl),
    Obj3 = wxXmlResource:xrcctrl(Manage, "createExternalEmail",  wxTextCtrl),
    Obj4 = wxXmlResource:xrcctrl(Manage, "updateExternalButton", wxButton),

    case wxListBox:getSelections(Obj) of
        {_, [Index]} ->
            Value = listBoxGet(Obj, Index),
            case eTodoUtils:getPeerInfo(Value) of
                {User, Email} ->
                    wxTextCtrl:setValue(Obj2, User),
                    wxTextCtrl:setValue(Obj3, Email),
                    wxButton:enable(Obj4);
                User ->
                    wxTextCtrl:setValue(Obj2, User),
                    wxButton:enable(Obj4)
            end;
        _ ->
            wxButton:disable(Obj4)
    end,
    State.

manageExternalOkEvent(_Type, _Id, _Frame,
                   State = #guiState{manExternalDlg = Manage,
                                     user           = User,
                                     activeTodo     = {ETodo, _Index}}) ->
    Obj      = wxXmlResource:xrcctrl(Manage, "manageExternalBox", wxListBox),
    Owners   = getItems(Obj),
    UserCfg  = eTodoDB:readUserCfg(User),
    UserCfg2 = UserCfg#userCfg{ownerCfg = Owners},
    eTodoDB:saveUserCfg(UserCfg2),
    wxDialog:hide(Manage),
    setOwner(obj("ownerChoice", State), User, ETodo#etodo.owner),
    eGuiFunctions:fillEmailCheckBox(State),
    State.

manageExternalCancelEvent(_Type, _Id, _Frame,
                       State = #guiState{manExternalDlg = Manage}) ->
    Obj1 = wxXmlResource:xrcctrl(Manage, "createExternalTxt",    wxTextCtrl),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createExternalEmail",  wxTextCtrl),
    wxTextCtrl:setValue(Obj1, ""),
    wxTextCtrl:setValue(Obj2, ""),
wxDialog:hide(Manage),
    State.

%%====================================================================
%% Manage task lists.
%%====================================================================
manageListsButtonEvent(_Type, _Id, _Frame,
                       State = #guiState{manListsDlg = Manage,
                                         user        = User}) ->
    Obj = wxXmlResource:xrcctrl(Manage, "manageListBox", wxListBox),
    TodoLists = getTodoLists(User),
    wxListBox:clear(Obj),
    [wxListBox:append(Obj, List) || List <- TodoLists],
    wxDialog:setSize(Manage, {250, 250}),
    wxDialog:show(Manage),
    State#guiState{updList = []}.

createListButtonEvent(_Type, _Id, _Frame,
                      State = #guiState{manListsDlg = Manage}) ->
    Obj1  = wxXmlResource:xrcctrl(Manage, "manageListBox", wxListBox),
    Obj2  = wxXmlResource:xrcctrl(Manage, "createListTxt", wxTextCtrl),
    Lists = getItems(Obj1),
    NewList = wxTextCtrl:getValue(Obj2),
    wxTextCtrl:setValue(Obj2, ""),
    IllegalChars = eTodoUtils:containsIllegalChars(NewList),
    case {NewList, IllegalChars} of
        {"", _} ->
            State;
        {?defTaskList, _} ->
            State;
        {_, true} ->
            State;
        {NewList, false} ->
            case catch list_to_integer(NewList) of
                {'EXIT', _} ->
                    case lists:member(NewList, [?defInbox,
                                                ?defLoggedWork| Lists]) of
                        false ->
                            wxListBox:append(Obj1, NewList),
                            State;
                        true ->
                            State
                    end;
                _ ->
                    %% Do not allow lists named as integer, it could
                    %% conflict with a sublist.
                    State
            end
    end.

removeListButtonEvent(_Type, _Id, _Frame,
                      State = #guiState{manListsDlg = Manage}) ->
    Obj  = wxXmlResource:xrcctrl(Manage, "manageListBox", wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createListTxt", wxTextCtrl),
    case wxListBox:getSelections(Obj) of
        {_, [Index]} ->
            case listBoxGet(Obj, Index) of
                ?defTaskList ->
                    ok;
                _ ->
                    wxTextCtrl:setValue(Obj2, ""),
                    wxListBox:delete(Obj, Index)
            end;
        _ ->
            ok
    end,
    State.

updateListButtonEvent(_Type, _Id, _Frame,
                      State = #guiState{manListsDlg = Manage, updList = Upd}) ->
    Obj  = wxXmlResource:xrcctrl(Manage, "manageListBox", wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createListTxt", wxTextCtrl),
    {_, [Index]} = wxListBox:getSelections(Obj),
    Lists = getItems(Obj),
    OldValue = listBoxGet(Obj, Index),
    NewValue = wxTextCtrl:getValue(Obj2),
    case catch list_to_integer(NewValue) of
        {'EXIT', _} ->
            case lists:member(NewValue, [?defInbox,
                                         ?defLoggedWork,
                                         ?defShowStatus | Lists]) of
                false ->
                    wxListBox:setString(Obj, Index, NewValue),
                    wxTextCtrl:setValue(Obj2, ""),
                    State#guiState{updList = Upd ++ [{OldValue, NewValue}]};
                true ->
                    State
            end;
        _ ->
            State
    end.

manageListBoxEvent(_Type, _Id, _Frame,
                   State = #guiState{manListsDlg = Manage}) ->
    Obj  = wxXmlResource:xrcctrl(Manage, "manageListBox",    wxListBox),
    Obj2 = wxXmlResource:xrcctrl(Manage, "createListTxt",    wxTextCtrl),
    Obj3 = wxXmlResource:xrcctrl(Manage, "updateListButton", wxButton),
    case wxListBox:getSelections(Obj) of
        {_, [Index]} ->
            case listBoxGet(Obj, Index) of
                ?defTaskList ->
                    wxButton:disable(Obj3);
                Value ->
                    wxTextCtrl:setValue(Obj2, Value),
                    wxButton:enable(Obj3)
            end;
        _ ->
            wxButton:disable(Obj3)
    end,
    State.

manageListOkEvent(_Type, _Id, _Frame,
                  State = #guiState{manListsDlg = Manage,
                                    updList     = Upd,
                                    user        = User}) ->
    wxDialog:hide(Manage),
    [eTodoDB:moveTodosToTaskList(User, To, [From]) || {From, To} <- Upd],
    Obj   = wxXmlResource:xrcctrl(Manage, "manageListBox", wxListBox),
    Lists = getItems(Obj),
    setTaskLists(Lists, State),
    updateTodoWindow(State).

manageListCancelEvent(_Type, _Id, _Frame,
                      State = #guiState{manListsDlg = Manage}) ->
    wxDialog:hide(Manage),
    State.

addListButtonEvent(_Type, _Id, _Frame,
                   State = #guiState{addListDlg = AddList,
                                     user       = User,
                                     activeTodo = {ETodo, _}}) ->
    Obj = wxXmlResource:xrcctrl(AddList, "listCheckListBox", wxCheckListBox),
    wxCheckListBox:clear(Obj),
    TodoLists = getTodoLists(User),
    CheckedLists = eTodoDB:getLists(User, ETodo#etodo.uidDB),
    Extra = CheckedLists -- TodoLists,
    [wxCheckListBox:append(Obj, List)|| List <- TodoLists ++ Extra],
    checkItemsInList(Obj, CheckedLists),
    wxDialog:show(AddList),
    State.

listCheckListBoxEvent(_Type, _Id, _Frame,
                      State = #guiState{addListDlg = AddList}) ->
    Obj = wxXmlResource:xrcctrl(AddList, "listCheckListBox", wxCheckListBox),
    checkItemsInList(Obj, [?defTaskList]),
    State.

listOkEvent(_Type, _Id, _Frame,
            State = #guiState{addListDlg = AddList,
                              user       = User,
                              activeTodo = {ETodo, Index}}) ->
    TaskList = getTaskList(State),
    Obj   = wxXmlResource:xrcctrl(AddList, "listCheckListBox", wxCheckListBox),
    Lists = getCheckedItems(Obj),
    eTodoDB:assignLists(User, ETodo#etodo.uidDB, Lists),
    wxDialog:hide(AddList),
    ListsObj = obj("addedToLists", State),
    wxStaticText:setLabel(ListsObj, makeStr(Lists)),
    ETodo2 = ETodo#etodo{lists = makeStr(Lists), listsDB = Lists},
    case lists:member(TaskList, Lists) of
        true ->
            State2 = State#guiState{activeTodo = {ETodo2, Index}},
            Rows2  = updateRows(ETodo2, State2#guiState.rows),
            State2#guiState{rows = Rows2};
        false ->
            State2 = updateTodoWindow(State),
            focusAndSelect(State2#guiState{activeTodo = {undefined, -1}})
    end.

listCancelEvent(_Type, _Id, _Frame, State = #guiState{addListDlg = AddList}) ->
    wxDialog:hide(AddList),
    State.

%%====================================================================
%% Insert signature into comment field.
%%====================================================================
commentButtonEvent(_Type, _Id, _Frame, State) ->
    Signature = "\n" ++ toStr(date()) ++ " " ++ State#guiState.user ++ ": ",
    CommentField = obj("commentAreaSTC", State),
    wxStyledTextCtrl:setFocus(CommentField),
    Line = wxStyledTextCtrl:getCurrentLine(CommentField),
    LEnd = wxStyledTextCtrl:getLineEndPosition(CommentField, Line),
    wxStyledTextCtrl:insertText(CommentField, LEnd, Signature),
    wxNotebook:changeSelection(obj("commentNotebook", State), 0),
    wxStyledTextCtrl:setCurrentPos(CommentField, LEnd + length(Signature)),
    wxStyledTextCtrl:setSelectionStart(CommentField, LEnd + length(Signature)),
    State.

sendTaskButtonEvent(command_button_clicked, _Id, _Frame,
                    State = #guiState{activeTodo = {ETodo, _}, user = User}) ->
    Text   = ETodo#etodo.description,
    Users  = ETodo#etodo.sharedWithDB,
    ConCfg = default(eTodoDB:getConnection(User), #conCfg{}),
    From   = ConCfg#conCfg.email,
    ePeerEM:sendMsg(User, Users, {systemEntry, ETodo#etodo.uidDB}, Text),
    sendTaskAsEmail(User, From, Users, ETodo#etodo.uidDB, Text),
    State;
sendTaskButtonEvent(context_menu, _Id, _Frame,
                    State = #guiState{activeTodo = {ETodo, _}}) ->
    UidStr = eTodoUtils:convertUid(ETodo#etodo.uidDB),
    Link   = eHtml:aTag([{href, UidStr}], "eTodo"),
    toClipboard(Link, State).

sendTaskAsEmail(_User, undefined, _Users, _UIDDB, _Text) ->
    ok;
sendTaskAsEmail(User, From, Users, UIDDB, Text) ->
    Msg     = eHtml:generateSystemMsgEmail(User, UIDDB, Text),
    Msg2    = iolist_to_binary(Msg),
    UserCfg = eTodoDB:readUserCfg(User),
    doSendTaskAsEmail(User, UserCfg#userCfg.ownerCfg, From, Users, Msg2).

doSendTaskAsEmail(_User, undefined, _From, _Users, _Msg) ->
    ok;
doSendTaskAsEmail(_User, _ExternalUsers, _From, [], _Msg) ->
    ok;
doSendTaskAsEmail(User, ExternalUsers, From, [ExtUser|Rest], Msg) ->
    sendIfExternal(User, ExternalUsers, From, ExtUser, Msg),
    doSendTaskAsEmail(User, ExternalUsers, From, Rest, Msg).

sendIfExternal(_User, [], _From, _ExtUser, _Msg) ->
    ok;
sendIfExternal(User, [ExtUser|Rest], From, Peer, Msg) ->
    case eTodoUtils:getPeerInfo(ExtUser) of
        {Peer, Email} ->
            EmailMsg = eMime:constructMail(User, "eTodo task update",
                                           From, From, [Email], Msg),
            eSMTP:sendMail(From, [Email], EmailMsg);
        _ ->
            sendIfExternal(User, Rest, From, ExtUser, Msg)
    end.

%%====================================================================
%% Log work button
%%====================================================================
logWorkButtonEvent(_Type, _Id, _Frame, State = #guiState{activeTodo = {#etodo{uidDB = Uid}, _}}) ->
    openWorkLog(Uid, State);
logWorkButtonEvent(_Type, _Id, _Frame, State) ->
    eTodoVaultGui:dismiss_work_log(State).

openWorkLog(Uid, State = #guiState{user = User}) ->
    withWorkLogTask(fun populateWorkLog/3, State#guiState{logWorkTask = {User, Uid}}).

withWorkLogTask(Action, State = #guiState{user = User, logWorkTask = {User, Uid}}) ->
    try
        case eTodoDB:getTodo(Uid) of
            #todo{} = Todo -> Action(integer_to_list(Uid), Todo, State);
            undefined -> eTodoVaultGui:dismiss_work_log(State)
        end
    catch
        throw:{vault_error, Reason} ->
            Clean = eTodoVaultGui:dismiss_work_log(State),
            eTodoVaultGui:notify(State#guiState.frame, eTodoVault:error_text(Reason)),
            Clean
    end;
withWorkLogTask(_, State = #guiState{logWorkTask = undefined}) ->
    State;
withWorkLogTask(_, State) ->
    eTodoVaultGui:dismiss_work_log(State).

populateWorkLog(Uid, Todo, State = #guiState{logWorkDlg = LWDlg, user = User}) ->
    HoursObj   = wxXmlResource:xrcctrl(LWDlg, "workHours",       wxSpinCtrl),
    MinutesObj = wxXmlResource:xrcctrl(LWDlg, "workMinutes",     wxSpinCtrl),
    DateObj    = wxXmlResource:xrcctrl(LWDlg, "workDate",        wxDatePickerCtrl),
    DescObj    = wxXmlResource:xrcctrl(LWDlg, "workDesc",        wxTextCtrl),
    EstObj     = wxXmlResource:xrcctrl(LWDlg, "timeEstimate",    wxSpinCtrl),
    SpentObj   = wxXmlResource:xrcctrl(LWDlg, "timeSpent",       wxStaticText),
    RemObj     = wxXmlResource:xrcctrl(LWDlg, "timeRemaining",   wxSpinCtrl),
    WLCheckB   = wxXmlResource:xrcctrl(LWDlg, "workLogCheckBox", wxCheckBox),
    TLCheckB   = wxXmlResource:xrcctrl(LWDlg, "timeLogCheckBox", wxCheckBox),

    Date2      = case wxDatePickerCtrl:getValue(DateObj) of
                     {{2001,1,1}, _} ->
                         Date = date(),
                         wxDatePickerCtrl:setValue(DateObj, {Date, {1,0,0}}),
                         Date;
                     {Date, _} ->
                         Date
                 end,
    wxDatePickerCtrl:setToolTip(DateObj, getWeekDay(Date2)),

    {Date2, Hours, Minutes} = eTodoDB:getLoggedWork(User, Uid, Date2),
    {Estimate, Remaining}  = eTodoDB:getTime(Uid),
    {ok, Desc, ShowInWorkLog, ShowInTimeLog} = eTodoDB:getWorkDescAll(Uid),
    Desc2 = getWorkDesc(Desc, toStr(Todo#todo.description)),
    Spent = eTodoDB:getAllLoggedWork(Uid) ++ " h",
    LTime = eTodoDB:getAllLoggedWorkDate(Uid),
    wxStaticText:setToolTip(SpentObj, constructTooltip(LTime)),

    wxSpinCtrl:setValue(HoursObj,   Hours),
    wxSpinCtrl:setValue(MinutesObj, Minutes),
    wxTextCtrl:setValue(DescObj,    Desc2),
    wxSpinCtrl:setValue(EstObj,     Estimate),
    wxStaticText:setLabel(SpentObj, Spent),
    wxSpinCtrl:setValue(RemObj,     Remaining),
    wxCheckBox:setValue(WLCheckB,   default(ShowInWorkLog, false)),
    wxCheckBox:setValue(TLCheckB,   default(ShowInTimeLog, false)),

    wxDialog:show(LWDlg),

    wxSpinCtrl:setFocus(HoursObj),
    State.

logWorkCancelEvent(_Type, _Id, _Frame, State) ->
    eTodoVaultGui:dismiss_work_log(State).

logWorkOkEvent(_Type, _Id, _Frame, State) ->
    withWorkLogTask(fun saveWorkLog/3, State).

saveWorkLog(Uid, _Todo, State = #guiState{logWorkDlg = LWDlg, user = User}) ->
    HoursObj   = wxXmlResource:xrcctrl(LWDlg, "workHours",       wxSpinCtrl),
    MinutesObj = wxXmlResource:xrcctrl(LWDlg, "workMinutes",     wxSpinCtrl),
    DateObj    = wxXmlResource:xrcctrl(LWDlg, "workDate",        wxDatePickerCtrl),
    DescObj    = wxXmlResource:xrcctrl(LWDlg, "workDesc",        wxTextCtrl),
    EstObj     = wxXmlResource:xrcctrl(LWDlg, "timeEstimate",    wxSpinCtrl),
    RemObj     = wxXmlResource:xrcctrl(LWDlg, "timeRemaining",   wxSpinCtrl),
    WLCheckB   = wxXmlResource:xrcctrl(LWDlg, "workLogCheckBox", wxCheckBox),
    TLCheckB   = wxXmlResource:xrcctrl(LWDlg, "timeLogCheckBox", wxCheckBox),

    Hours      = wxSpinCtrl:getValue(HoursObj),
    Minutes    = wxSpinCtrl:getValue(MinutesObj),
    Estimate   = wxSpinCtrl:getValue(EstObj),
    Remaining  = wxSpinCtrl:getValue(RemObj),
    Desc       = wxTextCtrl:getValue(DescObj),
    DateTime   = wxDatePickerCtrl:getValue(DateObj),
    ShowInWL   = wxCheckBox:isChecked(WLCheckB),
    ShowInTL   = wxCheckBox:isChecked(TLCheckB),

    {Date, _}  = DateTime,

    eTodoDB:logWork(User, Uid, Date, Hours, Minutes),
    eTodoDB:saveTime(Uid, Estimate, Remaining),
    eTodoDB:saveWorkDesc(Uid, Desc, ShowInWL, ShowInTL),

    eTodoVaultGui:dismiss_work_log(State).

workDateEvent(_Type, _Id, _Frame, State) ->
    withWorkLogTask(fun populateWorkLog/3, State).

workLogStartDateEvent(_Type, _Id, _Frame, State) ->
    eGuiFunctions:generateWorkLog(State).

%%====================================================================
%% About
%%====================================================================
helpMenu1Event(_Type, _Id, _Frame, State) ->
    {ok, Cwd} = file:get_cwd(),
    FileUri   = getFileURI(),
    Dir       = FileUri ++ filename:join([Cwd, getRootDir(),
                                          "www", "docs", "eTodo.html"]),
    wx_misc:launchDefaultBrowser(re:replace(Dir, " ", "%20", [{return, list}])),
    State.

updateMenuEvent(_Type, _Id, _Frame, State) ->
    {ok, Cwd} = file:get_cwd(),
    ETodoDir  = code:lib_dir(eTodo),
    BaseDir   = filename:basename(code:lib_dir(eTodo)),
    WorkDir   = filename:join([ETodoDir, ".."]),
    LinkedDir = filename:join([BaseDir, "priv", "www", "linkedFiles"]),
    file:set_cwd(WorkDir),
    FileList = filelib:fold_files(BaseDir, ".*", true,
                                  fun (File, Acc) ->
                                          Pos1 = string:str(File, LinkedDir),
                                          Pos2 = string:str(File, ".git"),
                                          Pos3 = string:str(File, ".rebar"),
                                          Pos4 = string:str(File, ".DS_Store"),

                                          case {Pos1, Pos2 + Pos3 + Pos4} of
                                              {1, _} ->
                                                  Acc;
                                              {_Pos1, Pos} when Pos > 0 ->
                                                  Acc;
                                              _ ->
                                                  [File|Acc]
                                          end
                                  end, []),
    zip:zip("eTodo.zip", FileList),
    Zip = filename:join([WorkDir, "eTodo.zip"]),
    file:set_cwd(Cwd),
    State2 = linkFileMenuEvent(undefined, undefined, undefined,
                               State#guiState{updateFile = Zip}),
    file:delete(Zip),
    State2.

aboutMenuEvent(_Type, _Id, _Frame, State = #guiState{aboutDlg = About}) ->
    wxDialog:showModal(About),
    State.

getFileURI() ->
    case os:type() of
        {win32, _} ->
            "file:///";
        _->
            "file://"
    end.

%%====================================================================
%% Construct proxy link
%%====================================================================
proxyLinkMenuEvent(_Type, _Id, _Frame, State) ->
    case application:get_env(eTodo, mistWebLinkHost) of
        {ok, HostPort} when is_list(HostPort) ->
            Link = "https://" ++ HostPort ++ "/",
            eTodo:systemEntry(system, "<" ++ Link ++ "> opens the web UI "
                              "through the relay. Link added to clipboard."),
            toClipboard(Link, State);
        _ ->
            eTodo:systemEntry(system, "No relay link, mistWebLinkHost is "
                              "not configured."),
            State
    end.

%%====================================================================
%% Link view
%%====================================================================
linkViewMenuEvent(_Type, _Id, _Frame, State = #guiState{user = User}) ->
    case eTodoMist:web_base_url(User) of
        undefined ->
            eTodo:systemEntry(system, "Failed to link view, "
                              "web server not running"),
            State;
        Base ->
            List   = toStr(getTaskList(State)),
            Search = wxComboBox:getValue(obj("searchText", State)),
            Link   = Base ++ "/?list=" ++ uri_string:quote(List) ++
                case Search of
                    "" -> "";
                    _  -> "&q=" ++ uri_string:quote(Search)
                end,
            eTodo:systemEntry(system, "<" ++ Link ++ "> shows the view in a "
                              "browser. Link added to clipboard."),
            toClipboard(Link, State)
    end.

linkTimeReportMenuEvent(_Type, _Id, _Frame, State) ->
    webClientRemoved(State).

checkBoxUseFilterEvent(_Type, _Id, _Frame, State) ->
    updateTodoWindow(State).

linkFileMenuEvent(_Type, _Id, _Frame, State) ->
    Scheme = case State#guiState.updateFile of
                 undefined -> "https://";
                 _         -> "etodo-update://"
             end,
    case makeFileLink(State) of
        {ok, _File, Url0, _Inline} ->
            Url = Scheme ++ string:prefix(Url0, "https://"),
            eTodo:systemEntry(system, "<" ++ Url ++
                                  "> link to file added to clipboard."),
            toClipboard(Url, State#guiState{updateFile = undefined});
        _ ->
            State
    end.

%%====================================================================
%% Copy
%%====================================================================
copyMenuEvent(_Type, _Id, _Frame, State) ->
    doCopy(State).

copyToolEvent(_Type, _Id, _Frame, State) ->
    doCopy(State).

doCopy(State = #guiState{rows = Rows}) ->
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),
    case findSelected(TodoList) of
        Index when Index >= 0 ->
            ETodo = getETodoAtIndex(Index, Rows),
            State#guiState{clipBoard = ETodo};
        _ ->
            State
    end.

%%====================================================================
%% Cut
%%====================================================================
cutMenuEvent(_Type, _Id, _Frame, State) ->
    doCut(State).

cutToolEvent(_Type, _Id, _Frame, State) ->
    doCut(State).

doCut(State) ->
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),
    case findSelected(TodoList) of
        Index when Index >= 0 ->
            {ETodo, State2} = delAndUpdate(Index, TodoList, TaskList, State),
            focusAndSelect(Index, State2#guiState{activeTodo = {undefined, -1},
                                                  clipBoard  = ETodo});
        _ ->
            State
    end.

delAndUpdate(Index, TodoList, TaskList, State = #guiState{rows = Rows,
                                                          user = User}) ->
    ETodo  = getETodoAtIndex(Index, Rows),
    wxListCtrl:deleteItem(TodoList, Index),
    Rows2  = eRows:deleteRow(ETodo#etodo.uidDB, State#guiState.rows),
    State2 = State#guiState{rows = Rows2},
    eTodoDB:delTodo(ETodo#etodo.uidDB, TaskList, User, false),
    State3 = deleteAndUpdate(Index, TodoList, State2),
    {ETodo, State3}.

%%====================================================================
%% Toolbar "Move down"
%%====================================================================
moveDownMenuEvent(Type, Id, Frame, State) ->
    moveDownToolEvent(Type, Id, Frame, State).

moveDownToolEvent(_Type, _Id, _Frame, State = #guiState{rows = Rows}) ->
    TaskList  = getTaskList(State),
    TodoList  = getTodoList(TaskList, State),
    Row       = wxListCtrl:getItemCount(TodoList),
    case findSelected(TodoList) of
        Index when Index < Row - 1 ->
            User  = State#guiState.user,
            ETodo1 = getETodoAtIndex(Index, Rows),
            ETodo2 = getETodoAtIndex(Index + 1, Rows),
            eTodoDB:moveDown(User, TaskList,
                             ETodo1#etodo.uidDB, ETodo2#etodo.uidDB),
            wxListCtrl:freeze(TodoList),
            State2 = updateTodo(TodoList, ETodo1, Index + 1, State),
            State3 = updateTodo(TodoList, ETodo2, Index,     State2),
            Rows2  = swapRows(ETodo1, ETodo2, State3#guiState.rows),
            wxListCtrl:ensureVisible(TodoList, Index + 1),
            wxListCtrl:setItemState(TodoList, Index + 1,
                                    ?wxLIST_STATE_SELECTED,
                                    ?wxLIST_STATE_SELECTED),
            wxListCtrl:thaw(TodoList),
            State3#guiState{activeTodo = {ETodo1, Index + 1}, rows = Rows2};
        _ ->
            State
    end.

%%====================================================================
%% Toolbar "Forward"
%%====================================================================
forwardToolEvent(_Type, _Id, _Frame, State) ->
    drillDown(State).

%%====================================================================
%% Toolbar "Back"
%%====================================================================
backToolEvent(_Type, _Id, _Frame, State = #guiState{drillDown = [Uid]}) ->
    Back    = xrcId("backTool"),
    ToolBar = State#guiState.toolBar,
    wxToolBar:enableTool(ToolBar, Back, false),
    State2 = updateTodoWindow(State#guiState{drillDown = []}),
    {Index, _} = findIndex(Uid, State2#guiState.rows),
    focusAndSelect(Index, State2);
backToolEvent(_Type, _Id, _Frame, State = #guiState{drillDown = [Uid|Rest]}) ->
    Back    = xrcId("backTool"),
    ToolBar = State#guiState.toolBar,
    wxToolBar:enableTool(ToolBar, Back, true),
    State2 = updateTodoWindow(State#guiState{drillDown = Rest}),
    {Index, _} = findIndex(Uid, State2#guiState.rows),
    focusAndSelect(Index, State2).

%%====================================================================
%% Toolbar "Move first"
%%====================================================================
moveFirstMenuEvent(_Type, _Id, _Frame, State) ->
    case  delSelected(State) of
        {TaskList, TodoList, ETodo, State2} ->
            Todo = getTodo(ETodo),

            eTodoDB:insertTodo(#userInfo{userName = State#guiState.user,
                                         uid      = Todo#todo.uid,
                                         row      = 0,
                                         parent   = TaskList}, Todo),

            updateTodoWindow(State2),

            %% Make sure pasted task is selected after operation.
            wxListCtrl:setItemState(TodoList, 0,
                                    ?wxLIST_STATE_SELECTED,
                                    ?wxLIST_STATE_SELECTED),
            State2;
        _ ->

            State
    end.

delSelected(State) ->
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),
    case findSelected(TodoList) of
        Index when Index >= 0 ->
            {ETodo, State2} = delAndUpdate(Index, TodoList, TaskList, State),
            focusAndSelect(Index, State2#guiState{activeTodo = {undefined, -1}}),
            {TaskList, TodoList, ETodo, State2};
        _ ->
            State
    end.

getTodo(#etodo{statusDB     = Status,
               priorityDB   = Prio,
               uidDB        = Uid,
               doneTimeDB   = DoneTime,
               dueTimeDB    = DueTime,
               createTimeDB = CreateTime,
               description  = Description,
               comment      = Comment,
               progress     = Progress,
               sharedWithDB = SharedWith,
               owner        = Owner}) ->

    #todo{uid         = Uid,
          priority    = Prio,
          status      = Status,
          doneTime    = DoneTime,
          dueTime     = DueTime,
          createTime  = CreateTime,
          description = Description,
          comment     = Comment,
          progress    = Progress,
          sharedWith  = SharedWith,
          owner       = Owner}.

%%====================================================================
%% Toolbar "Move Last"
%%====================================================================
moveLastMenuEvent(_Type, _Id, _Frame, State = #guiState{user = User}) ->
    case delSelected(State) of
        {TaskList, TodoList, ETodo, State2} ->
            Row  = eTodoDB:getRow(User, TaskList),
            Todo = getTodo(ETodo),

            eTodoDB:addTodo(#userInfo{userName = User,
                                      uid      = Todo#todo.uid,
                                      row      = Row,
                                      parent   = tryInt(TaskList)}, Todo),

            updateTodoWindow(State2),

            %% Make sure pasted task is selected after operation.
            wxListCtrl:ensureVisible(TodoList, Row),
            wxListCtrl:setItemState(TodoList, Row,
                                    ?wxLIST_STATE_SELECTED,
                                    ?wxLIST_STATE_SELECTED),
            State2;
        _ ->

            State
    end.

%%====================================================================
%% Toolbar "Move up"
%%====================================================================
moveUpMenuEvent(Type, Id, Frame, State) ->
    moveUpToolEvent(Type, Id, Frame, State).

moveUpToolEvent(_Type, _Id, _Frame, State = #guiState{rows = Rows}) ->
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),
    case findSelected(TodoList) of
        Index when Index >= 1 ->
            User  = State#guiState.user,
            ETodo1 = getETodoAtIndex(Index - 1, Rows),
            ETodo2 = getETodoAtIndex(Index,     Rows),
            eTodoDB:moveUp(User, TaskList,
                           ETodo1#etodo.uidDB, ETodo2#etodo.uidDB),
            wxListCtrl:freeze(TodoList),
            State2 = updateTodo(TodoList, ETodo1, Index,     State),
            State3 = updateTodo(TodoList, ETodo2, Index - 1, State2),
            Rows2  = swapRows(ETodo1, ETodo2, State3#guiState.rows),
            wxListCtrl:ensureVisible(TodoList, Index - 1),
            wxListCtrl:setItemState(TodoList, Index - 1,
                                    ?wxLIST_STATE_SELECTED,
                                    ?wxLIST_STATE_SELECTED),
            wxListCtrl:thaw(TodoList),
            State3#guiState{activeTodo = {ETodo2, Index - 1}, rows = Rows2};
        _ ->
            State
    end.

%%====================================================================
%% Toolbar
%%====================================================================
pasteMenuEvent(_Type, _Id, _Frame, State) ->
    doPaste(State).

pasteToolEvent(_Type, _Id, _Frame, State) ->
    doPaste(State).

doPaste(State = #guiState{clipBoard = #etodo{statusDB     = Status,
                                             priorityDB   = Prio,
                                             uidDB        = Uid,
                                             doneTimeDB   = DoneTime,
                                             dueTimeDB    = DueTime,
                                             createTimeDB = CreateTime,
                                             description  = Description,
                                             comment      = Comment,
                                             progress     = Progress,
                                             sharedWithDB = SharedWith,
                                             owner        = Owner}}) ->
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),

    Row = case findSelected(TodoList) of
              Index when Index >= 0 ->
                  Index;
              _ ->
                  eTodoDB:getRow(State#guiState.user, TaskList)
          end,

    NewTodo = #todo{uid         = Uid,
                    priority    = Prio,
                    status      = Status,
                    doneTime    = DoneTime,
                    dueTime     = DueTime,
                    createTime  = CreateTime,
                    description = Description,
                    comment     = Comment,
                    progress    = Progress,
                    sharedWith  = SharedWith,
                    owner       = Owner},
    doPaste(TaskList, TodoList, NewTodo, Row, State);
doPaste(State) ->
    %% No item in clipBoard.
    State.

doPaste(TaskList, TodoList, Todo, Index, State = #guiState{user = User}) ->
    Todos = eTodoDB:getTodos(User, TaskList),
    Todo2 = case lists:keymember(Todo#todo.uid, #todo.uid, Todos) of
                true ->
                    %% The task exist in this list,
                    %% make a new ref and create time.
                    Todo#todo{uid = makeRef(), createTime = {date(), time()}};
                false ->
                    Todo
            end,
    eTodoDB:insertTodo(#userInfo{userName = User,
                                 uid      = Todo2#todo.uid,
                                 row      = Index,
                                 parent   = TaskList}, Todo2),

    State2 = updateTodoWindow(State),
    %% Make sure pasted task is selected after operation.
    wxListCtrl:setItemState(TodoList, Index,
                            ?wxLIST_STATE_SELECTED,
                            ?wxLIST_STATE_SELECTED),
    State2.


%%====================================================================
%% Redo
%%====================================================================
redoMenuEvent(_Type, _Id, _Frame, State) ->
    doRedo(State).

redoToolEvent(_Type, _Id, _Frame, State) ->
    doRedo(State).

doRedo(State) ->
    eTodoDB:redo(),
    State2 = updateTodoWindow(State),
    case State2 of
        #guiState{rows = ETodos, activeTodo = {_ETodo, ActiveIndex}} ->
            ETodo2 = getETodoAtIndex(ActiveIndex, ETodos),
            updateGui(ETodo2, ActiveIndex,
                      State2#guiState{activeTodo = {ETodo2, ActiveIndex}});
        State2 ->
            State2
    end.

%%====================================================================
%% Reply
%%====================================================================
replyMenuEvent(_Type, _Id, _Frame, State = #guiState{reply = []}) ->
    wxWindow:setFocus(obj("msgTextWin", State)),
    State;
replyMenuEvent(_Type, _Id, _Frame, State = #guiState{reply = Reply}) ->
    checkItemsInListWithClear(obj("userCheckBox", State), [Reply]),
    wxWindow:setFocus(obj("msgTextWin", State)),
    State.

replyAllMenuEvent(_Type, _Id, _Frame, State = #guiState{replyAll = []}) ->
    wxWindow:setFocus(obj("msgTextWin", State)),
    State;
replyAllMenuEvent(_Type, _Id, _Frame, State = #guiState{reply    = Sender,
                                                        replyAll = ReplyAll}) ->
    Obj1 = obj("userCheckBox",  State),
    Obj3 = obj("emailCheckBox", State),
    checkItemsInListWithClear(Obj1, [Sender|ReplyAll]),
    checkItemsInListWithClear(Obj3, [Sender|ReplyAll]),
    wxWindow:setFocus(obj("msgTextWin", State)),
    State.

%% Messages are written and sent in the Messages view.
sendChatMenuEvent(_Type, _Id, _Frame, State) ->
    wxWindow:setFocus(obj("msgTextWin", State)),
    State.

%%====================================================================
%% Print
%%====================================================================
printMenuItemEvent(_Type, _Id, _Frame, State = #guiState{print     = Print,
                                                         searchCfg = Cfg,
                                                         filter    = Filter,
                                                         user      = User}) ->
    SearchText = wxComboBox:getValue(obj("searchText", State)),
    TaskList   = getTaskList(State),
    Filter2    = useFilter(TaskList, Filter, State),
    HtmlPage   = eHtml:printTaskList(User, TaskList, Filter2, SearchText, Cfg),
    %% Save copy of printout to disk.
    FileName = filename:join([getRootDir(), "www", "printout"]),
    filelib:ensure_dir(FileName),
    file:write_file(filename:join([getRootDir(), "www", "printout.html"]),
                    HtmlPage),
    wxHtmlEasyPrinting:previewText(Print, HtmlPage),
    State.

%%====================================================================
%% Set avatar
%%====================================================================
setAvatarMenuItemEvent(_Type, _Id, _Frame, State = #guiState{user = User}) ->
    case getAvatarFile(State) of
        {?wxID_OK, AbsFileName} ->
            Image   = wxImage:new(AbsFileName),
            Options = [{quality, ?wxIMAGE_QUALITY_HIGH}],
            Width   = wxImage:getWidth(Image),
            Height  = wxImage:getHeight(Image),
            Image3  = case Width > Height of
                          true ->
                              Y      = round(64/Width * Height),
                              PosY   = round((64 - Y) / 2),
                              Image2 = wxImage:scale(Image, 64, Y, Options),
                              wxImage:size(Image2, {64, 64}, {0, PosY}, []);
                          false ->
                              X      = round(64/Height * Width),
                              PosX   = round((64 - X) / 2),
                              Image2 = wxImage:scale(Image, X, 64, Options),
                              wxImage:size(Image2, {64, 64}, {PosX, 0}, [])
                      end,
            Bitmap = wxBitmap:new(Image3),
            CustomPortrait = getRootDir() ++
                "/Icons/portrait_" ++ User ++ ".png",
            wxBitmap:saveFile(Bitmap, CustomPortrait, ?wxBITMAP_TYPE_PNG),
            CustomPortrait2 = getRootDir() ++
                "/www/priv/Icons/portrait_" ++ User ++ ".png",
            wxBitmap:saveFile(Bitmap, CustomPortrait2, ?wxBITMAP_TYPE_PNG),
            Updated = userStatusUpdate(State),
            (catch setPortrait(User, Updated)),
            Updated;
        _ ->
            State
    end.

getAvatarFile(#guiState{frame = Frame}) ->
    WildCard = "BMP, JPEG, PNG and GIF files (*.bmp;*.gif;*.png;*.jpg)"
        "|*.bmp;*.gif;*.png;*.jpg",
    FileDlg = wxFileDialog:new(Frame, [{message, "Select avatar to use."},
                                       {wildCard, WildCard}]),
    Result = wxDialog:showModal(FileDlg),
    {Result, wxFileDialog:getPath(FileDlg)}.

%%====================================================================
%% Enter peer settings
%%====================================================================
settingsMenuEvent(_Type, _Id, _Frame,
                  State = #guiState{settingsDlg = Settings}) ->
    DefUserCfg = eTodoDB:readUserCfg(default),
    PeerUser   = eTodoDB:getConnection(DefUserCfg#userCfg.peerUser),
    ConCfg     = default(PeerUser, #conCfg{}),
    setDefaultValues(ConCfg, State),
    setDefaultValues(State),
    EmailObj     = wxXmlResource:xrcctrl(Settings, "emailAddress",   wxTextCtrl),
    ServerLabel  = wxXmlResource:xrcctrl(Settings, "m_staticText252", wxStaticText),
    ServerObj    = wxXmlResource:xrcctrl(Settings, "smtpServer",      wxTextCtrl),
    %% Preserve the original row-wise tab order and label association.
    wxWindow:moveAfterInTabOrder(ServerLabel, EmailObj),
    wxWindow:moveAfterInTabOrder(ServerObj, ServerLabel),
    wxDialog:show(Settings),
    State.

smtpEnabledEvent(_Type, _Id, _Frame,
                 State = #guiState{settingsDlg = Settings}) ->
    SMTPOnObj   = wxXmlResource:xrcctrl(Settings, "smtpEnabled",   wxCheckBox),
    SMTPSrvObj  = wxXmlResource:xrcctrl(Settings, "smtpServer",    wxTextCtrl),
    SMTPPortObj = wxXmlResource:xrcctrl(Settings, "smtpPort",      wxTextCtrl),
    SMTPUserObj = wxXmlResource:xrcctrl(Settings, "smtpUser",      wxTextCtrl),
    SMTPPwdObj  = wxXmlResource:xrcctrl(Settings, "smtpPwd",       wxTextCtrl),
    SMTPAuthObj = wxXmlResource:xrcctrl(Settings, "smtpAuth",      wxChoice),
    NotTimeObj  = wxXmlResource:xrcctrl(Settings, "notificationTime", wxSpinCtrl),
    EmailObj    = wxXmlResource:xrcctrl(Settings, "emailAddress",  wxTextCtrl),

    Enabled = wxCheckBox:isChecked(SMTPOnObj),
    [wxWindow:enable(Obj, [{enable, Enabled}]) ||
        Obj <- [SMTPSrvObj, SMTPPortObj, SMTPUserObj, SMTPPwdObj,
                SMTPAuthObj, NotTimeObj, EmailObj]],
    State.

msgFilterEvent(_Type, _Id, _Frame,
               State = #guiState{msgCfgDlg = Settings}) ->
    FilterObj  = wxXmlResource:xrcctrl(Settings, "msgFilter",      wxRadioBox),
    SChatObj   = wxXmlResource:xrcctrl(Settings, "showChat",       wxCheckBox),
    SAlarmObj  = wxXmlResource:xrcctrl(Settings, "showAlarm",      wxCheckBox),
    SSystemObj = wxXmlResource:xrcctrl(Settings, "showSystem",     wxCheckBox),
    AChoiceObj = wxXmlResource:xrcctrl(Settings, "msgAgentChoice", wxCheckListBox),

    case wxRadioBox:getSelection(FilterObj) of
        0 ->
            wxCheckBox:enable(SChatObj),
            wxCheckBox:enable(SAlarmObj),
            wxCheckBox:enable(SSystemObj),
            wxCheckListBox:disable(AChoiceObj);
        1 ->
            wxCheckBox:disable(SChatObj),
            wxCheckBox:disable(SAlarmObj),
            wxCheckBox:disable(SSystemObj),
            wxCheckListBox:enable(AChoiceObj)
    end,
    State.

setDefaultValues(State = #guiState{user = User, settingsDlg = Settings}) ->
    WPwdObj     = wxXmlResource:xrcctrl(Settings, "webPassword",      wxTextCtrl),
    EPortObj    = wxXmlResource:xrcctrl(Settings, "eTodoPort",        wxTextCtrl),
    SMTPOnObj   = wxXmlResource:xrcctrl(Settings, "smtpEnabled",      wxCheckBox),
    SMTPSrvObj  = wxXmlResource:xrcctrl(Settings, "smtpServer",       wxTextCtrl),
    SMTPPortObj = wxXmlResource:xrcctrl(Settings, "smtpPort",         wxTextCtrl),
    EHostObj    = wxXmlResource:xrcctrl(Settings, "eTodoHostName",    wxTextCtrl),
    SMTPUserObj = wxXmlResource:xrcctrl(Settings, "smtpUser",         wxTextCtrl),
    SMTPPwdObj  = wxXmlResource:xrcctrl(Settings, "smtpPwd",          wxTextCtrl),
    SMTPAuthObj = wxXmlResource:xrcctrl(Settings, "smtpAuth",         wxChoice),
    NotTimeObj  = wxXmlResource:xrcctrl(Settings, "notificationTime", wxSpinCtrl),

    IPAddr   = eTodoUtils:getIp(),
    UConCfg  = default(eTodoDB:getConnection(User), #conCfg{}),

    wxTextCtrl:setValue(EHostObj, default(UConCfg#conCfg.host, IPAddr)),

    #userCfg{smtpEnabled      = SMTPOn,
             smtpServer       = SMTPServer,
             smtpPort         = SMTPPort,
             smtpUser         = SMTPUser,
             smtpAuth         = SMTPAuth,
             smtpPwd          = SMTPPwd,
             conPort          = EPort,
             notificationTime = NTime} = eTodoDB:readUserCfg(User),

    wxTextCtrl:setValue(SMTPPortObj,  toStr(default(SMTPPort, 25))),
    wxCheckBox:setValue(SMTPOnObj,    default(SMTPOn, false)),
    wxTextCtrl:setValue(SMTPSrvObj,   default(SMTPServer, "")),
    wxTextCtrl:setValue(SMTPPwdObj,   default(SMTPPwd, "")),
    wxTextCtrl:setValue(SMTPUserObj,  default(SMTPUser, "")),
    wxTextCtrl:setValue(EPortObj,     toStr(default(EPort,  19000))),
    %% Only a hash of the web password is stored, it cannot be shown.
    wxTextCtrl:setValue(WPwdObj,      ""),
    wxWindow:setToolTip(WPwdObj,      "Leave empty to keep the current password"),
    wxSpinCtrl:setValue(NotTimeObj,   default(NTime, ?NotificationTime)),
    wxChoice:setStringSelection(SMTPAuthObj, default(SMTPAuth, "None")),

    smtpEnabledEvent(undefined, undefined, undefined, State).

setDefaultValues(ConCfg, #guiState{user = User, settingsDlg = Settings}) ->
    PeerObj  = wxXmlResource:xrcctrl(Settings, "peerUserName",  wxTextCtrl),
    HostObj  = wxXmlResource:xrcctrl(Settings, "hostName",      wxTextCtrl),
    PortObj  = wxXmlResource:xrcctrl(Settings, "peerPort",      wxTextCtrl),
    EHostObj = wxXmlResource:xrcctrl(Settings, "eTodoHostName", wxTextCtrl),
    EmailObj = wxXmlResource:xrcctrl(Settings, "emailAddress",  wxTextCtrl),

    UConCfg  = default(eTodoDB:getConnection(User), #conCfg{}),
    IPAddr   = eTodoUtils:getIp(),

    wxTextCtrl:setValue(EHostObj, default(UConCfg#conCfg.host,      IPAddr)),
    wxTextCtrl:setValue(PeerObj,  default(ConCfg#conCfg.userName,   "")),
    wxTextCtrl:setValue(HostObj,  default(ConCfg#conCfg.host,       "")),
    wxTextCtrl:setValue(EmailObj, default(UConCfg#conCfg.email,     "")),
    wxTextCtrl:setValue(PortObj,  toStr(default(ConCfg#conCfg.port, 19000))).

settingsOkEvent(_Type, _Id, _Frame, State = #guiState{settingsDlg = Settings,
                                                      user        = User}) ->
    PeerObj     = wxXmlResource:xrcctrl(Settings, "peerUserName",     wxTextCtrl),
    HostObj     = wxXmlResource:xrcctrl(Settings, "hostName",         wxTextCtrl),
    PortObj     = wxXmlResource:xrcctrl(Settings, "peerPort",         wxTextCtrl),
    WPwdObj     = wxXmlResource:xrcctrl(Settings, "webPassword",      wxTextCtrl),
    EPortObj    = wxXmlResource:xrcctrl(Settings, "eTodoPort",        wxTextCtrl),
    EHostObj    = wxXmlResource:xrcctrl(Settings, "eTodoHostName",    wxTextCtrl),
    EmailObj    = wxXmlResource:xrcctrl(Settings, "emailAddress",     wxTextCtrl),
    SMTPOnObj   = wxXmlResource:xrcctrl(Settings, "smtpEnabled",      wxCheckBox),
    SMTPSrvObj  = wxXmlResource:xrcctrl(Settings, "smtpServer",       wxTextCtrl),
    SMTPPortObj = wxXmlResource:xrcctrl(Settings, "smtpPort",         wxTextCtrl),
    SMTPUserObj = wxXmlResource:xrcctrl(Settings, "smtpUser",         wxTextCtrl),
    SMTPPwdObj  = wxXmlResource:xrcctrl(Settings, "smtpPwd",          wxTextCtrl),
    SMTPAuthObj = wxXmlResource:xrcctrl(Settings, "smtpAuth",         wxChoice),
    NotTimeObj  = wxXmlResource:xrcctrl(Settings, "notificationTime", wxSpinCtrl),

    PeerUser    = wxTextCtrl:getValue(PeerObj),
    PeerHost    = wxTextCtrl:getValue(HostObj),
    PeerPort    = wxTextCtrl:getValue(PortObj),

    WPwd        = wxTextCtrl:getValue(WPwdObj),

    SMTPEnabled = wxCheckBox:isChecked(SMTPOnObj),
    SMTPServer  = wxTextCtrl:getValue(SMTPSrvObj),
    SMTPPort    = wxTextCtrl:getValue(SMTPPortObj),
    SMTPUser    = wxTextCtrl:getValue(SMTPUserObj),
    SMTPPwd     = wxTextCtrl:getValue(SMTPPwdObj),
    SMTPAuth    = wxChoice:getStringSelection(SMTPAuthObj),

    EPort       = wxTextCtrl:getValue(EPortObj),
    EHost       = wxTextCtrl:getValue(EHostObj),
    EmailAddr   = wxTextCtrl:getValue(EmailObj),

    NotTime     = wxSpinCtrl:getValue(NotTimeObj),

    eTodoDB:updateConnection(#conCfg{userName   = PeerUser,
                                     host       = PeerHost,
                                     port       = toInt(PeerPort),
                                     updateTime = configured}),

    eTodoDB:updateConnection(#conCfg{userName   = User,
                                     host       = EHost,
                                     port       = toInt(EPort),
                                     email      = EmailAddr,
                                     updateTime = configured}),

    UserCfg  = eTodoDB:readUserCfg(User),
    WebPwd   = case WPwd of
                   "" -> UserCfg#userCfg.webPassword;
                   _  -> WPwd
               end,
    UserCfg2 = UserCfg#userCfg{peerUser         = PeerUser,
                               webPassword      = WebPwd,
                               smtpEnabled      = SMTPEnabled,
                               smtpServer       = SMTPServer,
                               smtpPort         = toInt(SMTPPort),
                               smtpUser         = SMTPUser,
                               smtpPwd          = SMTPPwd,
                               smtpAuth         = SMTPAuth,
                               conPort          = toInt(EPort),
                               notificationTime = NotTime},
    eTodoDB:saveUserCfg(UserCfg2),
    wxDialog:hide(Settings),
    eSMTP:updateConfig(),

    State.

toInt(Value) when is_list(Value) ->
    case catch list_to_integer(Value) of
        {'EXIT', _} ->
            19000;
        Integer ->
            Integer
    end.
webClientRemoved(State) ->
    eTodo:systemEntry(system, "The old web client has been removed, "
                      "links to it are no longer available."),
    State.

settingsCancelEvent(_Type, _Id, _Frame,
                    State = #guiState{settingsDlg = Settings}) ->
    wxDialog:hide(Settings),
    State.

msgSettingsButtonEvent(_Type, _Id, _Frame,
                       State = #guiState{msgCfgDlg = Settings,
                                         msgCfg    = {FilterUsed, CUsers},
                                         user      = User}) ->
    UserCfg    = default(eTodoDB:readUserCfg(User), []),
    UseFilter  = wxXmlResource:xrcctrl(Settings, "filterMsgCBox",  wxCheckBox),
    wxCheckBox:setValue(UseFilter, FilterUsed),
    Users      = lists:delete(User, eTodoDB:getUsers()),
    EmailUsers = eGuiFunctions:getUsersWithEmail(UserCfg#userCfg.ownerCfg),
    Choice = wxXmlResource:xrcctrl(Settings, "msgAgentChoice", wxCheckListBox),
    wxCheckListBox:clear(Choice),
    wxCheckListBox:appendStrings(Choice, Users ++ EmailUsers),
    checkItemsInList(Choice, CUsers),

    wxDialog:setSize(Settings, {270, 400}),
    wxDialog:show(Settings),
    msgFilterEvent(undefined, undefined, undefined, State).

msgSettingsCancelEvent(_Type, _Id, _Frame,
                       State = #guiState{msgCfgDlg = Settings}) ->
    wxDialog:hide(Settings),
    State.

msgSettingsOkEvent(_Type, _Id, _Frame,
                   State  = #guiState{msgCfgDlg = Settings, user = User}) ->
    UseFilter    = wxXmlResource:xrcctrl(Settings, "filterMsgCBox",  wxCheckBox),
    UserChoice   = wxXmlResource:xrcctrl(Settings, "msgAgentChoice", wxCheckListBox),
    Checked      = eGuiFunctions:getCheckedItems(UserChoice),

    Cfg          = {wxCheckBox:isChecked(UseFilter), Checked},
    wxDialog:hide(Settings),
    updateMsgWindow(State#guiState{msgCfg = Cfg}, User).

bookmarkBtnEvent(context_menu, _Id, _Frame,
                 State = #guiState{bookmCfg = BookmCfg}) ->
    Items = [Bookmark || {Bookmark, _Cfg} <- BookmCfg],
    case length(Items) > 0 of
        true ->
            showBookmarkMenu(Items, State);
        false ->
            State
    end;
bookmarkBtnEvent(_Type, _Id, _Frame, State = #guiState{manBookmDlg = Manage,
                                                       bookmCfg    = BookmCfg}) ->
    Obj = wxXmlResource:xrcctrl(Manage, "manageBookmarkBox", wxListBox),
    wxListBox:clear(Obj),
    [wxListBox:append(Obj, Bookmark) || {Bookmark, _Cfg} <- BookmCfg],
    wxDialog:setSize(Manage, {350, 350}),
    wxDialog:show(Manage),
    State.

%%====================================================================
%% Plugin events
%%====================================================================
pluginMenuItemEvent(_Type, _Id, _Frame, State = #guiState{pluginDlg = Plugins}) ->
    PluginList = ePluginServer:getInstalledPlugins(),
    Obj = wxXmlResource:xrcctrl(Plugins, "usePlugins", wxCheckListBox),
    wxCheckListBox:clear(Obj),
    [wxCheckListBox:append(Obj, Name) || {_, Name, _} <- PluginList],
    NList = [Plugin:getName() || Plugin <- ePluginServer:getConfiguredPlugins()],
    checkItemsInList(Obj, NList),
    wxDialog:show(Plugins),
    State.

pluginOkEvent(_Type, _Id, _Frame, State = #guiState{pluginDlg = Plugins}) ->
    wxDialog:hide(Plugins),
    Obj = wxXmlResource:xrcctrl(Plugins, "usePlugins", wxCheckListBox),
    PluginList      = ePluginServer:getInstalledPlugins(),
    PluginNameList  = getCheckedItems(Obj),
    PluginFNameList = [getFileName(Name, PluginList) || Name <- PluginNameList],
    ePluginServer:setConfiguredPlugins(PluginFNameList),
    State.

pluginCancelEvent(_Type, _Id, _Frame, State = #guiState{pluginDlg = Plugins}) ->
    wxDialog:hide(Plugins),
    State.

usePluginsEvent(_Type, _Id, _Frame, State = #guiState{pluginDlg = Plugins}) ->
    Obj1 = wxXmlResource:xrcctrl(Plugins, "usePlugins", wxCheckListBox),
    Obj2 = wxXmlResource:xrcctrl(Plugins, "pluginDesc", wxStaticText),
    Selected     = wxCheckListBox:getSelection(Obj1),
    Name         = wxCheckListBox:getString(Obj1, Selected),
    PluginList   = ePluginServer:getInstalledPlugins(),
    {_, _, Desc} = lists:keyfind(Name, 2, PluginList),
    wxStaticText:setLabel(Obj2, Desc),
    wxStaticText:wrap(Obj2, 180),
    State.

getFileName(Name, PluginList) ->
    {FName, Name, _Desc} = lists:keyfind(Name, 2, PluginList),
    FName.

%%====================================================================
%% Toolbar
%%====================================================================
configureSearchEvent(_Type, _Id, _Frame, State = #guiState{searchDlg = Search,
                                                           searchCfg = Cfg}) ->
    (catch setCfgColumns(Search, Cfg)),
    wxDialog:show(Search),
    State.

setCfgColumns(Search, Cfg) ->
    Obj = wxXmlResource:xrcctrl(Search, "searchColumns",  wxCheckListBox),
    Ext = [taskExternal(Col) || Col <- Cfg],
    checkItemsInListWithClear(Obj, Ext).

getCfgColumns(Search) ->
    Obj = wxXmlResource:xrcctrl(Search, "searchColumns",  wxCheckListBox),
    Ext = getCheckedItems(Obj),
    [taskInternal(Col) || Col <- Ext].

searchOkEvent(_Type, _Id, _Frame, State = #guiState{searchDlg = Search}) ->
    wxDialog:hide(Search),
    State#guiState{searchCfg = getCfgColumns(Search)}.

searchCancelEvent(_Type, _Id, _Frame, State = #guiState{searchDlg = Search}) ->
    wxDialog:hide(Search),
    State.

searchTextEvent(_Type, _Id, _Frame, State) ->
    SearchCB   = obj("searchText", State),
    SearchText = wxComboBox:getValue(SearchCB),
    case valueNotPresent(SearchCB, SearchText) of
        true ->
            wxComboBox:insert(SearchCB, SearchText, 0),
            case wxComboBox:getCount(SearchCB) > 15 of
                true ->
                    wxComboBox:delete(SearchCB, 15);
                false ->
                    ok
            end;
        false ->
            ok
    end,
    updateTodoWindow(State).

valueNotPresent(SearchCB, SearchText) ->
    Count = wxComboBox:getCount(SearchCB),
    valueNotPresent(SearchCB, SearchText, 0, Count).

valueNotPresent(_SearchCB, "", _Num, _Count) ->
    false; %% Do not add empty searches to combobox.
valueNotPresent(_SearchCB, _SearchText, Count, Count) ->
    true;
valueNotPresent(SearchCB, SearchText, Num, Count) ->
    case wxComboBox:getString(SearchCB, Num) of
        SearchText ->
            false;
        _ ->
            valueNotPresent(SearchCB, SearchText, Num + 1, Count)
    end.

%%====================================================================
%% Undo
%%====================================================================
undoMenuEvent(_Type, _Id, _Frame, State) ->
    checkUndoStatus(doUndo(State)).

undoToolEvent(_Type, _Id, _Frame, State) ->
    checkUndoStatus(doUndo(State)).

doUndo(State) ->
    eTodoDB:undo(),
    State2 = updateTodoWindow(State),
    case State2 of
        #guiState{rows = ETodos, activeTodo = {_ETodo, Index}} ->
            ETodo2 = getETodoAtIndex(Index, ETodos),
            updateGui(ETodo2, Index,
                      State2#guiState{activeTodo = {ETodo2, Index}});
        State2 ->
            State2
    end.

%%====================================================================
%% Gui event: unnamed events are received here.
%%====================================================================
confirmRemove(State, Frame, User, Type, GuiDesc) ->
    Dlg = wxMessageDialog:new(Frame, "Are you sure you want to remove " ++
                                  GuiDesc ++ "?",
                              [{caption, "Remove messages"},
                               {style,   ?wxYES_NO}]),
    case wxMessageDialog:showModal(Dlg) of
        ?wxID_YES ->
            delMessages(User, Type, State),
            wxMessageDialog:destroy(Dlg),
            updateMsgWindow(State, User);
        _ ->
            wxMessageDialog:destroy(Dlg),
            State
    end.

delMessages(User, shown, #guiState{msgCfg = {false, _Users}}) ->
    eTodoDB:delMessages(User, msgEntry);
delMessages(User, shown, #guiState{msgCfg = {true, Users}}) ->
    eTodoDB:delMessagesFromOrTo(User, Users);
delMessages(User, Type, _State) ->
    eTodoDB:delMessages(User, Type).

confirmRemoveLinked(State, Frame) ->
    Dlg = wxMessageDialog:new(Frame, "Are you sure you want to remove "
                              "linked files?",
                              [{caption, "Remove linked files"},
                               {style,   ?wxYES_NO}]),
    case wxMessageDialog:showModal(Dlg) of
        ?wxID_YES ->
            FileDir = filename:join([eTodoUtils:getUserCfgDir(), "linkedFiles"]),
            {ok, FileList} = file:list_dir(FileDir),
            [file:delete(filename:join([eTodoUtils:getUserCfgDir(),
                                        "linkedFiles", File])) ||
                File <- FileList],
            State;
        _ ->
            State
    end.

guiEvent(_Type, MenuOption, _Frame,
         State = #guiState{activeTodo = {ETodo, _}, user = User})
  when MenuOption >= ?plugins ->
    case is_record(ETodo, etodo) andalso eTodoDB:isProtected(ETodo#etodo.uidDB) of
        true -> eTodoVaultGui:notify(State#guiState.frame,
                                   "Plugins cannot access protected tasks.");
        false -> ePluginServer:eMenuEvent(User, MenuOption, ETodo)
    end,
    State;
guiEvent(_Type, ?clearMsg, Frame, State = #guiState{user = User}) ->
    confirmRemove(State, Frame, User, msgEntry, "chat messages");
guiEvent(_Type, ?clearShown, Frame, State = #guiState{user = User}) ->
    confirmRemove(State, Frame, User, shown, "shown chat messages");
guiEvent(_Type, ?clearSys, Frame, State = #guiState{user = User}) ->
    confirmRemove(State, Frame, User, systemEntry, "system messages");
guiEvent(_Type, ?clearRem, Frame, State = #guiState{user = User}) ->
    confirmRemove(State, Frame, User, alarmEntry, "reminders");
guiEvent(_Type, ?clearLinked, Frame, State) ->
    confirmRemoveLinked(State, Frame);

guiEvent(_Type, ?sortDef, _Frame, State = #guiState{user      = User}) ->
    eTodoDB:saveListCfg(User, sorted, default),
    updateTodoWindow(State);

guiEvent(_Type, ?sortAsc, _Frame, State = #guiState{popUpCol  = ColName,
                                                    user      = User}) ->

    eTodoDB:saveListCfg(User, sorted, {ascending, ColName}),
    updateTodoWindow(State);
guiEvent(_Type, ?sortDec, _Frame, State = #guiState{popUpCol  = ColName,
                                                    user      = User}) ->
    eTodoDB:saveListCfg(User, sorted, {descending, ColName}),
    updateTodoWindow(State);
guiEvent(_Type, Lists, _Frame, State = #guiState{user       = User,
                                                 activeTodo = {ETodo, Index}})
  when (Lists > ?lists) and (Lists < ?bookmarks) ->
    TodoLists = getTodoLists(User),
    List      = lists:nth(Lists - ?lists, TodoLists),
    OldLists  = ETodo#etodo.listsDB,
    NewLists =
        case {List, lists:member(List, OldLists)} of
            {?defTaskList, _} ->
                %% You cannot remove All Tasks list
                OldLists;
            {_, true} ->
                %% Remove list since it was already in list
                OldLists -- [List];
            {_, false} ->
                %% Add to list since it wasn't in the list
                lists:sort([List|OldLists])
        end,

    eTodoDB:assignLists(User, ETodo#etodo.uidDB, NewLists),

    ListsObj = obj("addedToLists", State),
    wxStaticText:setLabel(ListsObj, makeStr(NewLists)),

    ETodo2 = ETodo#etodo{lists = makeStr(NewLists), listsDB = NewLists},

    TaskList = getTaskList(State),
    case lists:member(TaskList, NewLists) of
        true ->
            State2 = State#guiState{activeTodo = {ETodo2, Index}},
            Rows2  = updateRows(ETodo2, State2#guiState.rows),
            State2#guiState{rows = Rows2};
        false ->
            State2 = updateTodoWindow(State),
            focusAndSelect(State2#guiState{activeTodo = {undefined, -1}})
    end;
guiEvent(_Type, Column, _Frame, State = #guiState{user = User})
  when (Column >= ?showcolumns) and (Column < ?sortColumns) ->
    saveColumnSizes(State),
    ColumnsInfo = eTodoDB:getColumns(User),
    Columns     = [Desc || {_Col, Desc} <- ColumnsInfo],
    ColumnDesc  = lists:nth(Column - ?showcolumns, Columns),
    ColumnInt   = taskInternal(ColumnDesc),
    ColumnSett  = default(eTodoDB:readListCfg(User, ColumnInt, visible), true),
    eTodoDB:saveListCfg(User, ColumnInt, visible, not ColumnSett),

    TaskList    = getTaskList(State),
    TodoList    = getTodoList(TaskList, State),
    [setColumnWidth(TodoList, User, Col, Desc) || {Col, Desc} <- ColumnsInfo],
    State;
guiEvent(_Type, ?sortColumns, _Frame, State = #guiState{sortColsDlg = SortCols,
                                                        user        = User}) ->
    ColumnsInfo = eTodoDB:getColumns(User),
    Obj = wxXmlResource:xrcctrl(SortCols, "sortColumnsBox", wxListBox),
    wxListBox:clear(Obj),
    [wxListBox:insert(Obj, Desc, Col) || {Col, Desc} <- ColumnsInfo],
    wxDialog:setSize(SortCols, {350, 350}),
    wxDialog:show(SortCols),
    State;
guiEvent(_Type, Bookmark, _Frame, State = #guiState{bookmCfg = BookmCfg})
  when Bookmark > ?bookmarks ->
    case lists:nth(Bookmark - ?bookmarks, BookmCfg) of
        {_, {TaskList, Filter, SearchCfg, SearchText}} ->
            wxComboBox:setValue(obj("searchText", State), SearchText),
            setSelection(obj("taskListChoice", State), TaskList),
            State2 = updateTodoWindow(State#guiState{filter    = Filter,
                                                     searchCfg = SearchCfg}),
            focusAndSelect(State2#guiState{activeTodo = {undefined, -1}});
        _ ->
            State
    end;
guiEvent(_Type, Status, _Frame,
         State = #guiState{popUpCol  = {row, Row}, user = User}) ->
    ETodo  = getETodoAtIndex(Row, State#guiState.rows),
    ETodo2 = ETodo#etodo{statusDB = toStatusDB(Status),
                         status   = toStr(toStatusDB(Status))},
    updateTodoInDB(User, ETodo2),
    TaskList = getTaskList(State),
    TodoList = getTodoList(TaskList, State),
    State2 = updateTodo(TodoList, ETodo2, Row, State),
    updateGui(ETodo, ETodo2, Row, State2);
guiEvent(_Type, FilterKey, _Frame, State = #guiState{filter  = Filter}) ->
    Filter2 = updateFilter(FilterKey, Filter),
    updateTodoWindow(State#guiState{filter = Filter2}).

%% Adds to filter if not present, removes if present.
updateFilter(Key , Filter) ->
    updateFilter(Key, Filter, []).

updateFilter(Key, [], SoFar)             -> [Key|SoFar];
updateFilter(Key, [Key | Filter], SoFar) -> Filter ++ SoFar;
updateFilter(Key, [Key2 | Rest],  SoFar) ->
    updateFilter(Key, Rest, [Key2 | SoFar]).

descNotebookEvent(_Type, _Id, _Frame, State) ->
    Notebook     = obj("descNotebook", State),
    CurrPage     = wxNotebook:getCurrentPage(Notebook),
    PreviewPage  = wxNotebook:getPage(Notebook, 1),
    case CurrPage of
        PreviewPage ->
            refreshDescriptionPreview(State);
        _ ->
            ok
    end,
    State.

commentNotebookEvent(_Type, _Id, _Frame, State) ->
    Notebook     = obj("commentNotebook", State),
    CurrPage     = wxNotebook:getCurrentPage(Notebook),
    PreviewPage  = wxNotebook:getPage(Notebook, 1),
    case CurrPage of
        PreviewPage ->
            refreshCommentPreview(State);
        _ ->
            ok
    end,
    State.

refreshDescriptionPreview(State) ->
    Obj      = obj("descAreaPreview", State),
    DescObj  = obj("descriptionAreaSTC", State),
    Descript = wxStyledTextCtrl:getText(DescObj),
    Page     = previewPage(taskPreview(Descript), DescObj),
    wxWebView:setPage(Obj, unicode:characters_to_list(Page, utf8), "").

refreshCommentPreview(State) ->
    Obj        = obj("commentAreaPreview", State),
    CommentObj = obj("commentAreaSTC",     State),
    Comment    = wxStyledTextCtrl:getText(CommentObj),
    Page       = previewPage(taskPreview(Comment), CommentObj),
    wxWebView:setPage(Obj, unicode:characters_to_list(Page, utf8), "").

taskPreview(Text) ->
    case eTodoDB:vaultLifetime() > 0 of
        true -> ["<pre>", mochiweb_html:escape(Text), "</pre>"];
        false -> eMd2Html:convert(Text)
    end.

previewPage(Page, Editor) ->
    BackgroundColour = wxStyledTextCtrl:getBackgroundColour(Editor),
    Background = colourToHex(BackgroundColour),
    Foreground = colourToHex(contrastingColour(BackgroundColour)),
    iolist_to_binary([
        "<!doctype html><html><head><meta charset=\"utf-8\">",
        "<style>",
        "html,body{margin:0;padding:0;background:", Background,
        ";color:", Foreground, ";}",
        "body{font-family:-apple-system,BlinkMacSystemFont,\"Helvetica Neue\",Helvetica,Arial,sans-serif;",
        "font-size:13px;line-height:1.5;padding:10px 12px;}",
        "p{margin:0 0 14px;} ul,ol{margin-top:0;margin-bottom:14px;}",
        "a{color:", Foreground, ";} pre,code{font-family:ui-monospace,Menlo,monospace;}",
        "</style></head><body>", Page, "</body></html>"
    ]).

colourToHex(Colour) ->
    {Red, Green, Blue, _Alpha} = Colour,
    list_to_binary(io_lib:format("#~2.16.0B~2.16.0B~2.16.0B",
                                 [Red, Green, Blue])).

contrastingColour({Red, Green, Blue, _Alpha}) when Red + Green + Blue < 384 ->
    {255, 255, 255, 255};
contrastingColour({_Red, _Green, _Blue, _Alpha}) ->
    {0, 0, 0, 255}.

mainNotebookEvent(_Type, _Id, _Frame, State) ->
    Notebook     = obj("mainNotebook",  State),
    CurrPage     = wxNotebook:getCurrentPage(Notebook),
    MsgPage      = wxNotebook:getPage(Notebook, 1),
    WorkReport   = wxNotebook:getPage(Notebook, 2),
    TimeReport   = wxNotebook:getPage(Notebook, 3),
    ScheduleRep  = wxNotebook:getPage(Notebook, 4),

    case CurrPage of
        MsgPage ->
            State2 = clearMsgCounter(
                       eGuiFunctions:reloadStaleMessages(State)),
            clearStatusBar(State2);
        WorkReport ->
            eGuiFunctions:generateWorkLog(State);
        TimeReport ->
            eGuiFunctions:generateTimeLog(State);
        ScheduleRep ->
            eGuiFunctions:generateSchedule(State);
        _ ->
            State
    end.

%%======================================================================
%% Function :
%% Purpose  :
%% Types    :
%%----------------------------------------------------------------------
%% Notes    :
%%======================================================================
getItems(Obj) ->
    Count = wxListBox:getCount(Obj),
    getItems(Obj, Count - 1, []).

getItems(_Obj, -1, Items) ->
    Items;
getItems(Obj, Index, Items) ->
    Item = listBoxGet(Obj, Index),
    getItems(Obj, Index - 1, [Item|Items]).

%%======================================================================
%% Function :
%% Purpose  :
%% Types    :
%%----------------------------------------------------------------------
%% Notes    :
%%======================================================================
checkItemsInList(Obj, List) ->
    Count = wxCheckListBox:getCount(Obj),
    checkItemsInList(Obj, Count - 1, List).

checkItemsInList(_Obj, -1, _List) ->
    ok;
checkItemsInList(Obj, Index, List) ->
    Item = wxCheckListBox:getString(Obj, Index),
    case member(Item, List) of
        true ->
            wxCheckListBox:check(Obj, Index);
        false ->
            ok
    end,
    checkItemsInList(Obj, Index - 1, List).

member(_Item, []) ->
    false;
member(Item, [Item|_Rest]) ->
    true;
member(Item, [User|Rest]) ->
    case string:tokens(Item, "<>") of
        [User, _Email] ->
            true;
        _ ->
            member(Item, Rest)
    end.

checkItemsInListWithClear(Obj, List) ->
    Count = wxCheckListBox:getCount(Obj),
    checkItemsInListWithClear(Obj, Count - 1, List).

checkItemsInListWithClear(_Obj, -1, _List) ->
    ok;
checkItemsInListWithClear(Obj, Index, List) ->
    Item = wxCheckListBox:getString(Obj, Index),
    case member(Item, List) of
        true ->
            wxCheckListBox:check(Obj, Index);
        false ->
            wxCheckListBox:check(Obj, Index, [{check, false}])
    end,
    checkItemsInListWithClear(Obj, Index - 1, List).


listBoxGet(Obj, Index) ->
    Count = wxListBox:getCount(Obj),
    case Index < Count of
        true ->
            wxListBox:getString(Obj, Index);
        false ->
            ""
    end.

constructTooltip(LTime) ->
    constructTooltip(LTime, []).

constructTooltip([], Acc) ->
    lists:flatten(lists:sublist(Acc, 1, 49));
constructTooltip([Time], Acc) ->
    constructTooltip([], [Time|Acc]);
constructTooltip([Time|Rest], Acc) ->
    constructTooltip(Rest, ["\n", Time|Acc]).
