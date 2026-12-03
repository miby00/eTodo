-module(etodo_browser_SUITE).

-export([all/0, init_per_suite/1, end_per_suite/1, password_generation/1,
         wide_task_details_pane/1]).

all() -> [password_generation, wide_task_details_pane].

init_per_suite(Config) ->
    ok = code:add_paths(filelib:wildcard(
        filename:join(project_root(), "web/backend/build/dev/erlang/*/ebin"))),
    PrivDir = proplists:get_value(priv_dir, Config),
    WebRoot = filename:join(PrivDir, "www"),
    ok = filelib:ensure_dir(filename:join(WebRoot, "assets/placeholder")),
    ok = file:make_symlink(
        filename:join(code:priv_dir(eTodo), "www/priv/gleam"),
        filename:join(WebRoot, "assets/gleam")),
    ok = file:write_file(filename:join(WebRoot, "secret.html"), secret_page()),
    ok = file:write_file(filename:join(WebRoot, "tasks.html"), tasks_page()),
    ok = file:make_symlink(filename:join(code:priv_dir(eTodo), "www/priv/css/etodo.css"),
                           filename:join(WebRoot, "etodo.css")),
    {ok, _} = application:ensure_all_started(inets),
    {ok, Httpd} = inets:start(httpd, [
        {port, 0}, {bind_address, {127, 0, 0, 1}}, {server_name, "localhost"},
        {server_root, PrivDir}, {document_root, WebRoot},
        {modules, [mod_get]}, {mime_types, [{"html", "text/html"},
                                           {"mjs", "text/javascript"},
                                           {"css", "text/css"}]}]),
    [{port, Port}] = httpd:info(Httpd, [port]),
    case etodo_test_browser:start(PrivDir) of
        {ok, Browser} ->
            [{httpd, Httpd}, {browser, Browser},
             {url, iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port),
                                    "/secret.html"])},
             {tasks_url, iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port),
                                          "/tasks.html"])} | Config];
        {skip, Reason} ->
            ok = inets:stop(httpd, Httpd),
            {skip, Reason};
        {error, Reason} ->
            ok = inets:stop(httpd, Httpd),
            ct:fail(Reason)
    end.

end_per_suite(Config) ->
    ok = etodo_test_browser:stop(proplists:get_value(browser, Config)),
    ok = inets:stop(httpd, proplists:get_value(httpd, Config)).

password_generation(Config) ->
    Browser = proplists:get_value(browser, Config),
    {ok, _} = etodo_test_browser:navigate(Browser, proplists:get_value(url, Config)),
    true = script(Browser, <<"
        const generator = document.getElementById('task-secret-generator');
        generator.dataset.submissions = '0';
        generator.addEventListener('submit', event => {
            event.preventDefault();
            generator.dataset.submissions = String(Number(generator.dataset.submissions) + 1);
        });
        const button = document.querySelector('button[form=\"task-secret-generator\"]');
        button.click();
        return button.disabled && generator.dataset.submissions === '0' &&
            document.getElementById('task-secret').value === 'saved password';">>),
    set_value(Browser, <<>>),
    wait_disabled(Browser, false),
    #{<<"submissions">> := <<"1">>, <<"fieldForm">> := <<"secret-editor">>,
      <<"buttonForm">> := <<"task-secret-generator">>} = script(Browser, <<"
        const field = document.getElementById('task-secret');
        const button = document.querySelector('button[form=\"task-secret-generator\"]');
        button.click();
        field.type = 'text';
        return {submissions: button.form.dataset.submissions, fieldForm: field.form.id,
            buttonForm: button.form.id};">>),
    set_value(Browser, <<"new unsaved password">>),
    wait_disabled(Browser, true),
    true = script(Browser, <<"
        document.querySelector('button[form=\"task-secret-generator\"]').click();
        return document.getElementById('task-secret-generator').dataset.submissions === '1' &&
            document.getElementById('task-secret').type === 'text';">>),
    set_value(Browser, <<>>),
    wait_disabled(Browser, false),
    set_value(Browser, <<" ">>),
    wait_disabled(Browser, true).

wide_task_details_pane(Config) ->
    Browser = proplists:get_value(browser, Config),
    ok = etodo_test_browser:set_window_size(Browser, 1400, 900),
    {ok, _} = etodo_test_browser:navigate(Browser, proplists:get_value(tasks_url, Config)),
    State = <<"
        const pane = document.getElementById('task-detail-pane');
        const details = pane.querySelector('.etodo-details');
        return {pane: getComputedStyle(pane).display,
            shown: details ? details.dataset.taskDetails : null,
            inCards: document.querySelectorAll('#todo-items > li > .etodo-details').length,
            selected: [...document.querySelectorAll('.etodo-selected')].map(c => c.dataset.uid).join()};">>,
    wait_for_state(Browser, State, #{<<"pane">> => <<"block">>, <<"shown">> => <<"1">>,
                                     <<"inCards">> => 1, <<"selected">> => <<"1">>}),
    true = script(Browser, <<"
        document.querySelector('#task-2 .etodo-title').click();
        return location.hash === '#task-2';">>),
    #{<<"shown">> := <<"2">>, <<"selected">> := <<"2">>} = script(Browser, State),
    true = script(Browser, <<"
        document.querySelector('#task-2 .etodo-row').dispatchEvent(
            new KeyboardEvent('keydown', {key: 'ArrowUp', bubbles: true}));
        return document.activeElement === document.querySelector('#task-1 .etodo-row');">>),
    #{<<"shown">> := <<"1">>, <<"selected">> := <<"1">>} = script(Browser, State),
    ok = etodo_test_browser:set_window_size(Browser, 900, 900),
    wait_for_state(Browser, State, #{<<"pane">> => <<"none">>, <<"shown">> => null,
                                     <<"inCards">> => 2, <<"selected">> => <<>>}).

wait_for_state(Browser, Script, Expected) ->
    wait_for_state(Browser, Script, Expected, erlang:monotonic_time(millisecond) + 5000).

wait_for_state(Browser, Script, Expected, Deadline) ->
    case script(Browser, Script) of
        Expected -> ok;
        Actual ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true -> timer:sleep(20), wait_for_state(Browser, Script, Expected, Deadline);
                false -> ct:fail({state, {expected, Expected}, {actual, Actual}})
            end
    end.

set_value(Browser, Value) ->
    true = script(Browser, iolist_to_binary([
        "const field = document.getElementById('task-secret'); field.value = ",
        json:encode(Value),
        "; field.dispatchEvent(new Event('input', {bubbles: true})); return true;"])).

wait_disabled(Browser, Disabled) ->
    wait_disabled(Browser, Disabled, erlang:monotonic_time(millisecond) + 5000).

wait_disabled(Browser, Disabled, Deadline) ->
    case script(Browser, <<"return document.querySelector("
                          "'button[form=\"task-secret-generator\"]').disabled;">>) of
        Disabled -> ok;
        Actual ->
            case erlang:monotonic_time(millisecond) < Deadline of
                true -> timer:sleep(20), wait_disabled(Browser, Disabled, Deadline);
                false -> ct:fail({generator_disabled, {expected, Disabled}, {actual, Actual}})
            end
    end.

script(Browser, Code) ->
    case etodo_test_browser:execute_script(Browser, Code) of
        {ok, Value} -> Value;
        {error, Reason} -> ct:fail({browser_script, Reason})
    end.

secret_page() ->
    ["<!doctype html><html><head><meta charset=\"utf-8\">",
     "<meta http-equiv=\"Content-Security-Policy\" content=\"default-src 'none'; script-src 'self'\">",
     "</head><body><form id=\"secret-editor\">",
     etodo_task_secret:password_field(<<"saved password">>),
     "</form><form id=\"task-secret-generator\"></form></body></html>"].

tasks_page() ->
    ["<!doctype html><html><head><meta charset=\"utf-8\">",
     "<link rel=\"stylesheet\" href=\"etodo.css\"></head><body><main>",
     "<div class=\"etodo-task-workspace\"><div class=\"etodo-task-list-pane\">",
     "<ul id=\"todo-items\">", [task_card(Uid) || Uid <- ["1", "2"]], "</ul></div>",
     "<aside id=\"task-detail-pane\" class=\"etodo-detail-pane\">",
     "<p class=\"etodo-detail-empty\">Select a task</p></aside></div></main>",
     "<script type=\"module\" src=\"assets/gleam/etodo_secret_field/",
     "etodo_task_split_init.mjs\"></script></body></html>"].

task_card(Uid) ->
    ["<li class=\"etodo-task-card\" id=\"task-", Uid, "\" data-uid=\"", Uid, "\">",
     "<input class=\"etodo-toggle\" id=\"details-", Uid, "\" type=\"checkbox\">",
     "<div class=\"etodo-row\"><div class=\"etodo-title\">Task ", Uid, "</div>",
     "<label class=\"etodo-info\" for=\"details-", Uid, "\">v</label></div>",
     "<div class=\"etodo-details\" data-task-details=\"", Uid, "\">",
     "<h2 class=\"etodo-detail-title\">Task ", Uid, "</h2></div></li>"].

project_root() ->
    filename:dirname(filename:dirname(
        proplists:get_value(source, ?MODULE:module_info(compile)))).
