X = 1 \
    2
foo: bar \
  baz
	echo $(X) \
	  more

bar:
	@echo unclosed 'quote
weird ) } $ $( ${
