-module(etodo_browser_SUITE).

-export([all/0, init_per_suite/1, end_per_suite/1, password_generation/1]).

all() -> [password_generation].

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
    {ok, _} = application:ensure_all_started(inets),
    {ok, Httpd} = inets:start(httpd, [
        {port, 0}, {bind_address, {127, 0, 0, 1}}, {server_name, "localhost"},
        {server_root, PrivDir}, {document_root, WebRoot},
        {modules, [mod_get]}, {mime_types, [{"html", "text/html"},
                                           {"mjs", "text/javascript"}]}]),
    [{port, Port}] = httpd:info(Httpd, [port]),
    case etodo_test_browser:start(PrivDir) of
        {ok, Browser} ->
            [{httpd, Httpd}, {browser, Browser},
             {url, iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port),
                                    "/secret.html"])} | Config];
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

project_root() ->
    filename:dirname(filename:dirname(
        proplists:get_value(source, ?MODULE:module_info(compile)))).
