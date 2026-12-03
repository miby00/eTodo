.PHONY: release gleam-backend gleam-frontend test

gleam-frontend:
	cd web/frontend && gleam build --target javascript
	mkdir -p priv/www/priv/gleam
	cp -R web/frontend/build/dev/javascript/. priv/www/priv/gleam/

gleam-backend: gleam-frontend
	cd web/backend && gleam build --target erlang

release: gleam-backend
	rebar3 release
	rm -f _build/default/rel/eTodo/etc/etodo.toml
	if [ -f config/etodo.toml ]; then \
		mkdir -p _build/default/rel/eTodo/etc && \
		cp config/etodo.toml _build/default/rel/eTodo/etc/etodo.toml; \
	fi

test: gleam-backend
	rebar3 eunit
