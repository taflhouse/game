# Environment: source .env.local, .env.staging, or .envrc before running
ENV ?= local

.PHONY: update build optim serve clean test games db-start db-stop db-reset

all: clean update build optim

update:
	wasm32-wasi-cabal update

build:
	# -j1: cabal's parallel job-server uses POSIX named semaphores, which are
	# flaky on macOS and intermittently crash with
	# "semWait: invalid argument (Bad file descriptor)".
	wasm32-wasi-cabal build -j1
	rm -rf public
	cp -r static public
	sed -i'' -e "s|__SUPABASE_URL__|$${SUPABASE_URL}|g" public/index.js
	sed -i'' -e "s|__SUPABASE_KEY__|$${SUPABASE_KEY}|g" public/index.js
	sed -i'' -e "s|__VAPID_PUBLIC_KEY__|$${VAPID_PUBLIC_KEY}|g" public/index.js
	$(eval my_wasm=$(shell wasm32-wasi-cabal list-bin app | tail -n 1))
	$(shell wasm32-wasi-ghc --print-libdir)/post-link.mjs --input $(my_wasm) --output public/ghc_wasm_jsffi.js
	cp -v $(my_wasm) public/

optim:
	wasm-opt -all -O2 public/app.wasm -o public/app.wasm
	wasm-tools strip -o public/app.wasm public/app.wasm

serve:
	http-server public

# --- Local Supabase ---

db-start:
	npx supabase start

db-stop:
	npx supabase stop

db-reset:
	npx supabase db reset

# --- Staging ---

staging-push:
	npx supabase db push --linked

test:
	cabal test "taflhouse:test:tests" --project-file=cabal.project.test

# Write e2e/games.txt again, after a change to the rules or to test/Games.hs.
games:
	WRITE_GAMES=1 cabal test "taflhouse:test:tests" --enable-tests --project-file=cabal.project.test

clean:
	rm -rf dist-newstyle public
