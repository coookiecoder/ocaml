TARGET = ft_is_palindrome

SOURCES = ft_is_palindrome.ml

OBJS = $(SOURCES:.ml=.cmx)

OCAMLC = ocamlopt
FLAGS =

all: $(TARGET)

$(TARGET): $(OBJS)
	$(OCAMLC) $(FLAGS) -o $(TARGET) $(OBJS)

%.cmx: %.ml
	$(OCAMLC) $(FLAGS) -c $<

clean:
	rm -f *.cmx *.cmi *.o

fclean:
	rm -f *.cmx *.cmi *.o $(TARGET)

depend:
	ocamldep $(SOURCES) > .depend

-include .depend