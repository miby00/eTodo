-module(eTodoVaultGui).

-export([manage/1, secret/1, clear/1, dismiss_work_log/1,
         allowed/2, notify/2, open_list/1]).

-ifdef(TEST).
-export([copy_secret/2, clear_clipboard/1]).
-endif.

-include_lib("eTodo/include/eTodo.hrl").
-include_lib("wx/include/wx.hrl").

open_list(State = #guiState{frame = Frame, user = User}) ->
    List = eGuiFunctions:getTaskList(State),
    case eTodoDB:vaultUnlocked(User, List) of
        true -> State;
        false ->
            manage_action(1, Frame, User, List),
            State
    end.

manage(State = #guiState{frame = Frame, user = User}) ->
    List = eGuiFunctions:getTaskList(State),
    Dialog = wxSingleChoiceDialog:new(
               Frame, "Selected list: " ++ List, "Protected lists",
               ["Protect selected list", "Unlock selected list",
                "Lock all protected lists", "Remove protection"]),
    try
        case wxSingleChoiceDialog:showModal(Dialog) of
            ?wxID_OK ->
                Action = wxSingleChoiceDialog:getSelection(Dialog),
                manage_action(Action, Frame, User, List),
                clear(State);
            _ -> State
        end
    after wxSingleChoiceDialog:destroy(Dialog)
    end.

manage_action(0, Frame, User, List) ->
    case confirm(Frame, "Encrypt this list and its subtasks? Sharing and linked "
                 "files/images and active reminders must be removed first. Old backups and database "
                 "logs can still contain the original plaintext.") of
        true ->
            case password(Frame, "Choose a secret password") of
                cancel -> ok;
                Password ->
                    case password(Frame, "Repeat the secret password") of
                        Password -> result(Frame, eTodoDB:protectList(User, List, Password)),
                                    schedule_lock();
                        cancel -> ok;
                        _ -> notify(Frame, eTodoVault:error_text(password_mismatch))
                    end
            end;
        false -> ok
    end;
manage_action(1, Frame, User, List) ->
    case password(Frame, "Secret password for " ++ List) of
        cancel -> ok;
        Password ->
            result(Frame, eTodoDB:unlockList(User, List, Password)),
            schedule_lock()
    end;
manage_action(2, _Frame, _User, _List) ->
    eTodoDB:lockVaults();
manage_action(3, Frame, User, List) ->
    case confirm(Frame, "Remove encryption from this list and all its tasks? "
                 "Unlock it first and remove every secret/password field. "
                 "The remaining task content will be stored as plaintext.") of
        true -> result(Frame, eTodoDB:unprotectList(User, List));
        false -> ok
    end.

password(Frame, Prompt) ->
    Dialog = wxTextEntryDialog:new(Frame, Prompt,
                [{caption, "Protected lists"},
                 {style, ?wxOK bor ?wxCANCEL bor ?wxTE_PASSWORD}]),
    try
        case wxTextEntryDialog:showModal(Dialog) of
            ?wxID_OK -> wxTextEntryDialog:getValue(Dialog);
            _ -> cancel
        end
    after wxTextEntryDialog:destroy(Dialog)
    end.

confirm(Frame, Text) ->
    Dialog = wxMessageDialog:new(Frame, Text,
                [{caption, "Protected lists"},
                 {style, ?wxYES_NO bor ?wxNO_DEFAULT bor ?wxICON_WARNING}]),
    try wxMessageDialog:showModal(Dialog) =:= ?wxID_YES
    after wxMessageDialog:destroy(Dialog)
    end.

result(_Frame, ok) -> ok;
result(Frame, {error, Reason}) -> notify(Frame, eTodoVault:error_text(Reason)).

notify(Frame, Text) ->
    Dialog = wxMessageDialog:new(Frame, Text,
                [{caption, "Protected lists"}, {style, ?wxOK bor ?wxICON_INFORMATION}]),
    try wxMessageDialog:showModal(Dialog)
    after wxMessageDialog:destroy(Dialog)
    end.

schedule_lock() ->
    case get(etodo_vault_gui_timer) of
        undefined -> ok;
        Ref -> erlang:cancel_timer(Ref)
    end,
    case eTodoDB:vaultLifetime() of
        0 -> erase(etodo_vault_gui_timer), ok;
        Seconds ->
            put(etodo_vault_gui_timer,
                erlang:send_after(Seconds * 1000, self(), lockProtectedViews))
    end.

clear(State) ->
    Clean = (dismiss_work_log(State))#guiState{
               activeTodo = {undefined, -1}, clipBoard = undefined, delayedUpdate = undefined},
    State1 = eGuiFunctions:updateGui(undefined, -1, Clean),
    [wxStyledTextCtrl:emptyUndoBuffer(eGuiFunctions:obj(Name, State1)) ||
        Name <- ["descriptionAreaSTC", "commentAreaSTC"]],
    eGuiFunctions:updateTodoWindow(State1).

dismiss_work_log(State = #guiState{logWorkDlg = Dialog}) ->
    wxDialog:hide(Dialog),
    Control = fun(Name, Type) -> wxXmlResource:xrcctrl(Dialog, Name, Type) end,
    wxTextCtrl:changeValue(Control("workDesc", wxTextCtrl), ""),
    Spent = Control("timeSpent", wxStaticText),
    wxStaticText:setLabel(Spent, ""),
    wxStaticText:setToolTip(Spent, ""),
    Date = Control("workDate", wxDatePickerCtrl),
    wxDatePickerCtrl:setValue(Date, eGuiFunctions:date2wxDate(undefined)),
    wxDatePickerCtrl:setToolTip(Date, ""),
    [wxSpinCtrl:setValue(Control(Name, wxSpinCtrl), 0) ||
        Name <- ["workHours", "workMinutes", "timeEstimate", "timeRemaining"]],
    [wxCheckBox:setValue(Control(Name, wxCheckBox), false) ||
        Name <- ["workLogCheckBox", "timeLogCheckBox"]],
    State#guiState{logWorkTask = undefined}.

secret(State = #guiState{activeTodo = {undefined, _}, frame = Frame}) ->
    notify(Frame, "Select a task first."),
    State;
secret(State = #guiState{activeTodo = {Todo, _}, frame = Frame}) ->
    Uid = Todo#etodo.uidDB,
    case eTodoDB:isProtected(Uid) of
        false -> notify(Frame, eTodoVault:error_text(secret_requires_protected_task));
        true ->
            case eTodoDB:getSecret(Uid) of
                {ok, Value} -> secret_dialog(Frame, Uid, Value);
                {error, Reason} -> notify(Frame, eTodoVault:error_text(Reason))
            end
    end,
    State.

secret_dialog(Frame, Uid, Value) ->
    Dialog = wxDialog:new(Frame, ?wxID_ANY, "Task secret/password",
                          [{size, {520, 290}}]),
    Sizer = wxBoxSizer:new(?wxVERTICAL),
    Label = wxStaticText:new(Dialog, ?wxID_ANY,
              "Optional secret (empty removes it). Copies may remain in clipboard history."),
    Input = wxTextCtrl:new(Dialog, ?wxID_ANY,
               [{value, unicode:characters_to_list(Value)}, {style, ?wxTE_PASSWORD}]),
    wxTextCtrl:setMaxLength(Input, 4096),
    Reveal = wxCheckBox:new(Dialog, ?wxID_ANY, "Reveal"),
    Revealed = wxTextCtrl:new(Dialog, ?wxID_ANY, [{style, ?wxTE_READONLY}]),
    wxWindow:hide(Revealed),
    Copy = wxButton:new(Dialog, ?wxID_ANY, [{label, "Copy secret"}]),
    Lifetime = eTodoDB:vaultLifetime() * 1000,
    Deadline = erlang:monotonic_time(millisecond) + Lifetime,
    [wxSizer:add(Sizer, Item, [{flag, ?wxEXPAND bor ?wxALL}, {border, 8}]) ||
        Item <- [Label, Input, Reveal, Revealed, Copy]],
    Buttons = wxDialog:createButtonSizer(Dialog, ?wxOK bor ?wxCANCEL),
    wxSizer:add(Sizer, Buttons, [{flag, ?wxALIGN_RIGHT bor ?wxALL}, {border, 8}]),
    wxWindow:setSizer(Dialog, Sizer),
    wxCheckBox:connect(Reveal, command_checkbox_clicked,
      [{callback, fun(_, _) ->
          Show = wxCheckBox:isChecked(Reveal) andalso
                 erlang:monotonic_time(millisecond) < Deadline,
           wxTextCtrl:changeValue(Revealed, case Show of
               true -> wxTextCtrl:getValue(Input);
               false -> ""
           end),
           wxWindow:show(Revealed, [{show, Show}]),
           wxSizer:layout(Sizer)
       end}]),
    wxButton:connect(Copy, command_button_clicked,
      [{callback, fun(_, _) ->
           case erlang:monotonic_time(millisecond) < Deadline of
               true -> copy_secret(Dialog, wxTextCtrl:getValue(Input));
               false -> wxDialog:endModal(Dialog, ?wxID_CANCEL)
           end
       end}]),
    Env = wx:get_env(),
    Timer = spawn(fun() ->
        receive cancel -> ok
        after Lifetime ->
            wx:set_env(Env),
            wxTextCtrl:changeValue(Input, ""),
            wxTextCtrl:changeValue(Revealed, ""),
            wxDialog:endModal(Dialog, ?wxID_CANCEL)
        end
    end),
    try
        case wxDialog:showModal(Dialog) of
            ?wxID_OK -> result(Frame, eTodoDB:saveSecret(Uid, wxTextCtrl:getValue(Input)));
            _ -> ok
        end
    after
        Timer ! cancel,
        wxTextCtrl:changeValue(Input, ""),
        wxTextCtrl:changeValue(Revealed, ""),
        wxDialog:destroy(Dialog)
    end.

copy_secret(Frame, Value) ->
    Clipboard = wxClipboard:get(),
    case wxClipboard:open(Clipboard) of
        false -> notify(Frame, "Could not open the system clipboard.");
        true ->
            Written = wxClipboard:setData(Clipboard, wxTextDataObject:new([{text, Value}])),
            wxClipboard:close(Clipboard),
            case Written of
                false -> notify(Frame, "Could not copy the secret.");
                true ->
                    Env = wx:get_env(),
                    Pid = spawn(fun() ->
                        receive cancel -> ok
                        after 30000 ->
                            wx:set_env(Env),
                            clear_clipboard(Value)
                        end
                    end),
                    {ok, Pid}
            end
    end.

clear_clipboard(Value) ->
    Clipboard = wxClipboard:get(),
    case wxClipboard:open(Clipboard) of
        false -> logger:notice("Could not clear the secret clipboard: clipboard unavailable");
        true ->
            Data = wxTextDataObject:new(),
            case wxClipboard:getData(Clipboard, Data) of
                true ->
                    case wxTextDataObject:getText(Data) =:= Value of
                        true -> wxClipboard:clear(Clipboard);
                        false -> ok
                    end;
                false -> logger:notice("Could not read the clipboard for conditional secret clearing")
            end,
            wxTextDataObject:destroy(Data),
            wxClipboard:close(Clipboard)
    end.

allowed(Name, #guiState{activeTodo = {Todo, _}}) when Todo =/= undefined ->
    Restricted = ["shareButton", "sendTaskButton", "linkViewMenu",
                  "linkTimeReportMenu", "linkFileMenu", "printMenuItem",
                  "copyMenu", "copyTool", "cutMenu", "cutTool",
                  "timerTool", "timerOk", "commentButton", "setReminderButton"],
    not (lists:member(Name, Restricted) andalso
         eTodoDB:isProtected(Todo#etodo.uidDB));
allowed(_, _) -> true.
