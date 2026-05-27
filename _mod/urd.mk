urd.cmo: urd.ml urd.cmi
	ocamlc -c $<
urd.cmi: urd.mli
	ocamlc -c $<
clean:
	$(RM) urd.cmi
	$(RM) urd.cmo
