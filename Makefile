.PHONY: test benchmark check baseline compare

test:
	dune test

benchmark:
	@dune exec --profile release bench/bench_fire.exe -- -ascii -quota 5 | grep -vi estimate

check: test benchmark

baseline:
	@$(MAKE) --no-print-directory benchmark > bench/baseline.txt

compare:
	@$(MAKE) --no-print-directory benchmark > bench/current.txt
	@dune exec bench/bench_diff.exe
