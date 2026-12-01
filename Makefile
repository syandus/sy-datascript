current_dir := $(shell pwd)
name := sy-datascript

.PHONY: all test test-clj test-node

upgrade-node-deep-deps:
	rm -rf node_modules
	rm -f package-lock.json
	npm install

upgrade-cljs-deps:
	clojure -M:sy-datascript:outdated --upgrade

watch:
	rm -f sy-datascript.js
	rm -f sy-datascript.js.map
	./node_modules/.bin/shadow-cljs -A:local-development watch sy-datascript

repl:
	node ./sy-datascript.js

test: test-clj test-node

test-clj:
	clojure -M:sy-datascript -m test.runner

test-node:
	clojure -M:sy-datascript -m test.runner --check
	./node_modules/.bin/shadow-cljs compile test
	node out/test.js
