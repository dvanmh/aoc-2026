B = _build
PACKAGES = str,unix,mtime,mtime.clock

$(B):
	mkdir -p $@

$(B)/aoc.cmx: aoc.ml | $(B)
	ocamlfind ocamlopt -package $(PACKAGES) -g -c -o $@ $<

$(B)/utils.cmx: utils.ml | $(B)
	ocamlfind ocamlopt -package $(PACKAGES) -g -c -o $@ $<

$(B)/day%.cmx: day%.ml $(B)/aoc.cmx $(B)/utils.cmx
	ocamlfind ocamlopt -I $(B) -package $(PACKAGES) -g -c -o $@ $<

$(B)/day%: $(B)/aoc.cmx $(B)/utils.cmx $(B)/day%.cmx
	ocamlfind ocamlopt $^ -package $(PACKAGES) -linkpkg -g -o $@

clean:
	rm -rf $(B)
