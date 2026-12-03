-module(eTodoVaultWeb).

-export([page/3, action/8, session/1]).

-include_lib("eTodo/include/eTodo.hrl").

page(Token, List, Task) ->
    eTodoMistAuth:with_vault_session(Token, read, fun(User, Csrf) ->
        {ok, render(User, Csrf, to_list(List), to_list(Task), "", false, view)}
    end).

session(Token) ->
    eTodoMistAuth:with_vault_session(Token, read, fun(_, _) ->
        {ok, iolist_to_binary(json:encode(
               #{<<"remaining">> => eTodoDB:vaultLifetime()}))}
    end).

action(Token, Csrf, <<"generate">>, List, _, _, Task, _) ->
    eTodoMistAuth:with_vault_session(Token, Csrf, fun(User, ExpectedCsrf) ->
        case parse_uid(Task) of
            {ok, _} ->
                {ok, render(User, ExpectedCsrf, to_list(List), to_list(Task), "", false, generate)};
            error ->
                {ok, render(User, ExpectedCsrf, to_list(List), "",
                            eTodoVault:error_text(invalid_task), false, view)}
        end
    end);
action(Token, Csrf, Action, List, Password, Confirm, Task, Secret) ->
    eTodoMistAuth:with_vault_session(Token, Csrf, fun(User, ExpectedCsrf) ->
        Name = to_list(List),
        Result = perform(Action, User, Name, Password, Confirm, Task, Secret),
        Message = case Result of
                      ok -> "Saved.";
                      {error, Reason} -> eTodoVault:error_text(Reason)
                  end,
        Mode = case {Action, Result} of
                   {<<"secret">>, ok} -> saved;
                   _ -> view
               end,
        {ok, render(User, ExpectedCsrf, Name, to_list(Task), Message,
                    Action =:= <<"lock">>, Mode)}
    end).

perform(<<"protect">>, User, List, Password, Password, _, _) ->
    eTodoDB:protectList(User, List, Password);
perform(<<"protect">>, _, _, _, _, _, _) -> {error, password_mismatch};
perform(<<"unlock">>, User, List, Password, _, _, _) ->
    eTodoDB:unlockList(User, List, Password);
perform(<<"lock">>, _, _, _, _, _, _) -> eTodoDB:lockVaults();
perform(<<"unprotect">>, User, List, _, _, _, _) ->
    eTodoDB:unprotectList(User, List);
perform(<<"secret">>, _, _, _, _, Task, Secret) ->
    case parse_uid(Task) of
        {ok, Uid} -> eTodoDB:saveSecret(Uid, Secret);
        error -> {error, invalid_task}
    end;
perform(_, _, _, _, _, _, _) -> {error, invalid_action}.

render(User, Csrf, SelectedList, Task, Message, Locked, Mode) ->
    {Selected, SecretUid} =
        case parse_uid(Task) of
            {ok, Uid} ->
                case eTodoDB:taskVaultList(User, Uid) of
                    {ok, VaultList} -> {VaultList, Uid};
                    undefined -> {SelectedList, undefined}
                end;
            error -> {SelectedList, undefined}
        end,
    #userCfg{lists = Lists0} = eTodoDB:readUserCfg(User),
    Lists = case Lists0 of
                undefined -> [];
                _ -> [L || L <- Lists0, L =/= ?defTaskList, L =/= ?defInbox]
            end,
    iolist_to_binary([
      "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">",
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
      "<title>eTodo - Protected lists</title>",
      "<link rel=\"stylesheet\" href=\"/assets/bootstrap.min.css\">",
      "<link rel=\"stylesheet\" href=\"/assets/etodo.css\">",
      "<script src=\"/assets/etodo.js\" defer></script></head><body",
      " data-protected-page=\"true\"",
      case Locked of true -> " data-vault-locked=\"true\""; false -> "" end,
      "><header class=\"border-bottom p-2\">",
      mochiweb_html:to_html(eMessagesView:browser_nav(<<"/protected">>, true)),
      "</header><main><div class=\"container etodo-container py-4\">",
      "<h1>Protected lists</h1><p>To get started, create a custom list in the task view, "
      "then choose it below and set a separate password. Open its tasks as usual. "
      "Use the key icon beside a task to open its secret/password.</p>",
      "<p>Return here to unlock a list or lock all lists. Unlock separately in each session. Access expires "
      "after ten minutes. Sharing, plugins, attachments, reminders and report exports "
      "are disabled for protected tasks. Lost passwords cannot be recovered.</p>",
      "<p>Existing database logs, previous backups and old peer copies may still "
      "contain plaintext. The web server is trusted to handle decrypted data.</p>",
      case Message of "" -> ""; _ -> ["<p role=\"status\">", esc(Message), "</p>"] end,
      form(Csrf, "lock", "", [
          "<button class=\"btn btn-warning\">Lock all protected lists</button>"]),
      case Lists of [] -> "<p>Create a custom list in the task view first.</p>";
          _ -> [list_card(User, Csrf, L, Selected, SecretUid, Mode) || L <- Lists]
      end,
      "</div></main></body></html>"
    ]).

list_card(User, Csrf, List, Selected, SecretUid, Mode) ->
    IsSelected = List =:= Selected,
    ShowSecret = IsSelected andalso SecretUid =/= undefined,
    Body = case eTodoDB:vaultInfo(User, List) of
        unprotected ->
            form(Csrf, "protect", List, [
                password_input("password", "Choose secret password", "new-password"),
                password_input("confirm", "Repeat secret password", "new-password"),
                "<p>Remove sharing, linked files/images and active reminders "
                "before conversion. All subtasks are encrypted too.</p>",
                "<button class=\"btn btn-primary\">Protect this list</button>"]);
        {protected, _} ->
            case eTodoDB:vaultLifetime(User, List) of
                0 ->
                    form(Csrf, "unlock", List, [
                        case ShowSecret of
                            true -> hidden("task", integer_to_list(SecretUid));
                            false -> ""
                        end,
                        "<div class=\"d-flex align-items-end gap-1\">",
                        password_input("password", "Secret password", "current-password",
                                       IsSelected),
                        "<button class=\"btn btn-primary mb-2\">Unlock</button></div>"]);
                Seconds ->
                    ["<p data-vault-remaining=\"", integer_to_list(Seconds),
                     "\">Unlocked - locks in ", integer_to_list(Seconds), " s</p>",
                     "<a class=\"btn btn-outline-primary my-2\" href=\"/?list=",
                     uri_string:quote(unicode:characters_to_binary(List)), "\"",
                     autofocus(IsSelected andalso (Mode =:= saved orelse not ShowSecret)),
                     ">Open tasks / add task</a>",
                     case ShowSecret of
                         true -> secret_editor(Csrf, List, SecretUid, Mode);
                         false -> ""
                     end,
                     form(Csrf, "unprotect", List, [
                         "<p>Removing protection writes task content as plaintext. "
                         "Unlock first and remove all secret fields.</p>",
                         "<button class=\"btn btn-outline-danger\" "
                         "data-vault-confirm=\"Remove encryption from all tasks in this list?\">"
                         "Remove protection</button>"])]
            end
    end,
    ["<section class=\"card p-3 my-3\"",
     case IsSelected of true -> " id=\"selected-list\""; false -> "" end,
     "><h2>", esc(List), "</h2>", Body, "</section>"].

secret_editor(Csrf, List, Uid, Mode) ->
    case eTodoDB:getTodo(Uid) of
        #todo{description = Description} ->
            case eTodoDB:getSecret(Uid) of
                {ok, Value} ->
                    Task = hidden("task", integer_to_list(Uid)),
                    {Draft, Status} = secret_draft(Value, Mode),
                    [form(Csrf, "secret", List, [
                        Task,
                        "<h3 class=\"h5 mt-2 text-break\">", esc(task_title(Description)), "</h3>",
                        "<label for=\"task-secret\">Secret / Password</label>",
                        etodo_task_secret:password_field(Draft),
                        "<button type=\"button\" class=\"btn btn-outline-secondary my-2\" "
                        "data-secret-reveal=\"task-secret\">Reveal / hide</button> ",
                        "<button type=\"button\" class=\"btn btn-outline-secondary\" "
                        "data-secret-copy=\"task-secret\">Copy secret</button> ",
                        "<button class=\"btn btn-primary\">Save secret</button>",
                        "<p>Empty removes the field. Clipboard history may retain copies. "
                        "Browser clipboard clearing cannot be guaranteed.</p>",
                        "<p role=\"status\" id=\"secret-status\">", esc(Status), "</p>"]),
                     "<form id=\"task-secret-generator\" method=\"post\" "
                     "action=\"/protected#task-secret\">",
                     hidden("csrf", Csrf), hidden("action", "generate"),
                     hidden("list", List), Task, "</form>"];
                {error, Reason} -> ["<p>", esc(eTodoVault:error_text(Reason)), "</p>"]
            end;
        undefined -> ""
    end.

secret_draft(Value, generate) ->
    try {etodo_task_secret:generate_password(), "Password generated. Select Save secret to keep it."}
    catch error:low_entropy -> {Value, "Could not securely generate a password. Try again."}
    end;
secret_draft(Value, _) -> {Value, ""}.

task_title(undefined) -> "Untitled task";
task_title(Description) ->
    case string:trim(Description) of
        [] -> "Untitled task";
        <<>> -> "Untitled task";
        Title -> Title
    end.

form(Csrf, Action, List, Body) ->
    ["<form method=\"post\" action=\"/protected",
     fragment(Action, List), "\" autocomplete=\"off\">",
     hidden("csrf", Csrf), hidden("action", Action), hidden("list", List),
     Body, "</form>"].

%% Browsers ignore autofocus when the URL targets a fragment; these
%% responses autofocus a field in the selected list, which scrolls it into view.
%% A failed secret save shows its error in the page-level status instead.
fragment(_, "") -> "";
fragment("unlock", _) -> "";
fragment("protect", _) -> "";
fragment("secret", _) -> "";
fragment(_, _) -> "#selected-list".

hidden(Name, Value) ->
    ["<input type=\"hidden\" name=\"", Name, "\" value=\"", esc(Value), "\">"].

password_input(Name, Label, Autocomplete) ->
    password_input(Name, Label, Autocomplete, false).

password_input(Name, Label, Autocomplete, Focus) ->
    ["<label>", Label, "<input class=\"form-control mb-2\" type=\"password\" "
     "name=\"", Name, "\" autocomplete=\"", Autocomplete,
     "\" required maxlength=\"4096\"", autofocus(Focus), "></label> "].

autofocus(true) -> " autofocus";
autofocus(false) -> "".

esc(Value) ->
    Bin = unicode:characters_to_binary(Value),
    binary:replace(
      binary:replace(
        binary:replace(
          binary:replace(Bin, <<"&">>, <<"&amp;">>, [global]),
          <<"<">>, <<"&lt;">>, [global]),
        <<">">>, <<"&gt;">>, [global]),
      <<"\"">>, <<"&quot;">>, [global]).

to_list(Value) -> unicode:characters_to_list(Value).

parse_uid(Value) ->
    try {ok, list_to_integer(to_list(Value))}
    catch error:badarg -> error
    end.
