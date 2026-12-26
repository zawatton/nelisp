server t
info (:name "fake" :version "1")
managed t (eglot-completion-at-point)
diags ((eglot-error "2:7" "2:12" "bogus is not defined ☃"))
hover "hover at 3:0"
defs (("def first():" 1))
imenu ("first")
capf 36 40 ("alpha_one" "alpha_two")
after "def first():
return bogus

first()
alph
"
formatted "def first():
    return bogus

first()
alph
"
renamed "def second():
    return bogus

second()
alph
"
diags ((eglot-error "2:11" "2:16" "bogus is not defined ☃") (eglot-error "6:0" "6:5" "bogus is not defined ☃"))
seen ["initialize" "initialized" "textDocument/didOpen" "workspace/didChangeConfiguration" "textDocument/hover" "textDocument/definition" "textDocument/documentSymbol" "textDocument/completion" "textDocument/formatting" "textDocument/didChange" "textDocument/rename" "textDocument/didChange" "textDocument/hover" "test/seen"]
server nil managed nil

