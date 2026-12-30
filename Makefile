
BASEDIR := $(shell pwd)

compile:
	./rebar3 compile

clean_queue:
	rm -rf QUEUE
	rm -rf logs

clean_build:
	rm -rf _build
	rm -rf rebar.lock

clean_all: clean_queue clean_build

rebuild: clean_all compile

release: compile
	./rebar3 as prod release \
	&& cd _build/prod/rel \
	&& tar -zcvf http_broker.tar.gz http_broker/ \
	&& cd $(BASE_DIR)

shell:
	ERL_FLAGS="+pc unicode -args_file config/vm.args -config config/sys.config" ./rebar3 shell
