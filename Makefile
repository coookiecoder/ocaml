SUBDIRS = ex00 ex01 ex02 ex03 ex04 ex05

all:
	@for dir in $(SUBDIRS); do $(MAKE) all -C $$dir; done

clean:
	@for dir in $(SUBDIRS); do $(MAKE) clean -C $$dir; done

fclean:
	@for dir in $(SUBDIRS); do $(MAKE) fclean -C $$dir; done

depend:
	@for dir in $(SUBDIRS); do $(MAKE) depend -C $$dir; done

re: fclean all
