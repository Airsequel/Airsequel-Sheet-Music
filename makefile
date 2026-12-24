.PHONY: help
help: makefile
	@tail -n +4 makefile | grep ".PHONY"


node_modules: package.json package-lock.json
	if test ! -d $@; then npm install; fi


# LilyTub (https://github.com/ad-si/LilyTub) built for WebAssembly
# (wasm32-wasip1), which engraves LilyPond files in the browser.
# Built from a fixed tag, whose commit is verified.
# To update, change both and run `make dist`.
LILYTUB_TAG := v0.1.16
LILYTUB_COMMIT := 055ce7b2c5cd84592f55acdfd84355f634973349
# Outside the project, so that its build (several GB) is not synced
LILYTUB_SRC := $(HOME)/.cache/airsequel-sheet-music/lilytub-$(LILYTUB_TAG)
LILYTUB := static/lilytub/version.json
# Rumpl (https://github.com/ad-si/Rumpl), which plays the MIDI files of
# LilyPond files, as built for LilyTub's playground
RUMPL := static/lilytub/rumpl.wasm

$(LILYTUB_SRC):
	rm -rf $(LILYTUB_SRC).tmp
	git clone --quiet --depth 1 --branch $(LILYTUB_TAG) \
		https://github.com/ad-si/LilyTub.git $(LILYTUB_SRC).tmp
	test "$$(git -C $(LILYTUB_SRC).tmp rev-parse HEAD)" = $(LILYTUB_COMMIT)
	mv $(LILYTUB_SRC).tmp $(LILYTUB_SRC)

$(LILYTUB): $(LILYTUB_SRC) scripts/pack-lilytub-data.mjs
	cd $(LILYTUB_SRC) && cargo build --locked --profile wasm \
		--target wasm32-wasip1 -p lilytub --no-default-features
	mkdir -p static/lilytub
	cp $(LILYTUB_SRC)/target/wasm32-wasip1/wasm/lilytub.wasm static/lilytub/
	node scripts/pack-lilytub-data.mjs \
		$(LILYTUB_SRC)/crates/lilytub/data static/lilytub/data.bin.gz
	echo '{"tag": "$(LILYTUB_TAG)", "commit": "$(LILYTUB_COMMIT)"}' > $@

$(RUMPL): $(LILYTUB_SRC)
	cd $(LILYTUB_SRC) && cargo build --locked --profile wasm \
		--target wasm32-unknown-unknown -p lilytub-playground-audio
	mkdir -p static/lilytub
	cp $(LILYTUB_SRC)/target/wasm32-unknown-unknown/wasm/lilytub_playground_audio.wasm $@


.PHONY: format
format:
	elmfmt -i src


.PHONY: start
start: node_modules elm.json elm-land.json $(LILYTUB) $(RUMPL)
	npx elm-land server


.PHONY: test
test: node_modules
	npx elm-land generate  # elm.json includes .elm-land/src
	npx elm-test
	npx elm-review


dist: node_modules elm.json elm-land.json $(LILYTUB) $(RUMPL) \
		$(shell find src) $(shell find static)
	npx elm-land build
	touch dist  # Update timestamp


.PHONY: deploy
deploy: dist
	netlify deploy --prod --dir=dist --site=airsequel-sheet-music
