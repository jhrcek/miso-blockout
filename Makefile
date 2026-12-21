.PHONY: update build optim format

all: update build optim

js: update-js build-js

update:
	wasm32-wasi-cabal update

repl: update
	wasm32-wasi-cabal repl miso-blockout -finteractive --repl-options='-fghci-browser -fghci-browser-port=8080'

watch:
	ghciwatch --after-startup-ghci :main --after-reload-ghci :main --watch app --debounce 50ms --command 'wasm32-wasi-cabal repl miso-blockout -finteractive --repl-options="-fghci-browser -fghci-browser-port=8080"'

build:
	wasm32-wasi-cabal build
	rm -rf public
	cp -r static public
	$(eval my_wasm=$(shell wasm32-wasi-cabal list-bin miso-blockout | tail -n 1))
	$(shell wasm32-wasi-ghc --print-libdir)/post-link.mjs --input $(my_wasm) --output public/ghc_wasm_jsffi.js
	cp -v $(my_wasm) public/

optim:
	wasm-opt -all --disable-compact-imports -O2 public/miso-blockout.wasm -o public/miso-blockout.wasm
	wasm-tools strip -o public/miso-blockout.wasm public/miso-blockout.wasm

serve:
	http-server public

clean:
	rm -rf dist-newstyle public

update-js:
	cabal update --with-ghc=javascript-unknown-ghcjs-ghc --with-hc-pkg=javascript-unknown-ghcjs-ghc-pkg

build-js:
	cabal build --with-ghc=javascript-unknown-ghcjs-ghc --with-hc-pkg=javascript-unknown-ghcjs-ghc-pkg
	cp -v ./dist-newstyle/build/javascript-ghcjs/ghc-9.12.2/*/x/miso-blockout/build/miso-blockout/miso-blockout.jsexe/all.js .
	rm -rf public
	cp -rv static public
	bunx --bun swc ./all.js -o public/index.js

format:
	git ls-files '*.hs' | xargs fourmolu -i
	cabal-fmt --inplace miso-blockout.cabal
