urd.cmi: urd.mli
	ocamlc -c $<
urd.cmo: urd.ml urd.cmi
	ocamlc -c $<
clean:
	$(RM) urd.cmi
	$(RM) urd.cmo
