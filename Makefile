STRAIGHT ?= $(firstword $(wildcard \
  $(HOME)/.config/emacs/.local/straight/build-* \
  $(HOME)/.emacs.d/.local/straight/build-*))
ifeq ($(STRAIGHT),)
$(error Cannot find a straight.el build directory; set STRAIGHT=/path/to/straight/build-NN.N)
endif
DEPS := compat cond-let dash llama magit magit-section seq transient with-editor
LOAD := -L . -L test $(foreach d,$(DEPS),-L $(STRAIGHT)/$(d))
EMACS ?= emacs

.PHONY: test compile clean

test:
	$(EMACS) -Q --batch $(LOAD) \
	  -l test/magit-review-test-helper.el \
	  -l test/magit-review-core-test.el \
	  -l test/magit-review-anchor-test.el \
	  -l test/magit-review-export-test.el \
	  -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch $(LOAD) \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile \
	  magit-review-core.el magit-review-anchor.el \
	  magit-review-render.el magit-review-export.el magit-review.el

clean:
	rm -f *.elc test/*.elc
