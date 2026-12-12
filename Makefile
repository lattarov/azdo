.PHONY: test integration compile checkdoc

DEPS ?= doom
export DEPS

test:
	test/run.sh test

integration:
	test/run.sh integration

compile:
	test/run.sh compile

checkdoc:
	test/run.sh checkdoc
