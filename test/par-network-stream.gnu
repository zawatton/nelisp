(autoload t t t t)
((plain nil) (process "par-ns" open) network t "+OK hi
" "127.0.0.1" (utf-8-unix . utf-8-unix))
((plain plain) (process "par-ns" open) network t "+OK hi
" "127.0.0.1" (utf-8-unix . utf-8-unix))
((plain network) (process "par-ns" open) network t "+OK hi
" "127.0.0.1" (utf-8-unix . utf-8-unix))
(no-buffer (process "par-ns" open) nil t)
(service-string (process "par-ns" open) (utf-8-dos . utf-8-dos))
(nowait connect open ("open
"))
(return-list (process "par-ns" open) :greeting "+OK hello
" :capabilities "+OK CAPA
" :type plain :error nil)
(refused file-error "make client process failed" "Connection refused")
(bad-host signalled error "nohost.invalid/80 Name or service not known")
(bad-type signalled error "Invalid connection type no-such-type")
