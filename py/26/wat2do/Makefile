help: ## show help
	@gawk 'BEGIN {FS = ":.*?##"; \
	         printf "\nUsage:\n  make \033[36m<target>\033[0m\n\ntargets:\n"} \
	       /^[~a-z0-9A-Z_%\.\/-]+:.*?##/ { \
	         printf("  \033[36m%-15s\033[0m %s\n", $$1, $$2) | "sort" }' \
	       $(MAKEFILE_LIST)

push: ## commit all, push to cloud
	@read -p "Reason? " msg; git commit -am "$$msg"; git push; git status

pdf: ~/tmp/wat2do.pdf ## pretty print wat2do.py to ~/tmp/wat2do.pdf

~/tmp/%.pdf : %.py Makefile ## .py ==> 3-column pdf
	@mkdir -p ~/tmp
	@echo "pdf-ing $@ ... "
	@a2ps -Br --quiet --landscape --chars-per-line=80 --line-numbers=1 \
	      --borders=no --pro=color --columns=3 -M letter -o - $< \
	      | ps2pdf - $@
	@open $@
