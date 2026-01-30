TARGET = ft_test_sign

SOURCES = ft_test_sign.ml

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