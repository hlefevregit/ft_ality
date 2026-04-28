NAME     = ft_ality
SRCDIR   = src
OCAMLOPT = ocamlfind ocamlopt
PACKAGES = tsdl

OBJS = $(SRCDIR)/config.cmx     \
       $(SRCDIR)/types.cmx      \
       $(SRCDIR)/automaton.cmx  \
       $(SRCDIR)/parser.cmx     \
       $(SRCDIR)/display.cmx    \
       $(SRCDIR)/run.cmx        \
       $(SRCDIR)/main.cmx

all: $(NAME)

$(SRCDIR)/%.cmx: $(SRCDIR)/%.ml
	$(OCAMLOPT) -package $(PACKAGES) -I $(SRCDIR) -c $< -o $@

$(NAME): $(OBJS)
	$(OCAMLOPT) -package $(PACKAGES) -linkpkg -I $(SRCDIR) $(OBJS) -o $(NAME)

clean:
	rm -f $(SRCDIR)/*.cmi $(SRCDIR)/*.cmx $(SRCDIR)/*.o

fclean: clean
	rm -f $(NAME)

re: fclean all

.PHONY: all clean fclean re