(echo nil t (("cli" "HELLO
" t)) nil nil)
(buffers ("one
local " 5) 5 ("one
two
local " 15) ("one
two

Process cli connection broken by remote peer
local " 61) "up

Process srv <127.0.0.1:PORT> deleted
" closed listen)
(client-closes (("srv <127.0.0.1:PORT>" closed "connection broken by remote peer
" nil 256)) closed 1 (error "Process srv <127.0.0.1:PORT> not running: connection broken by remote peer
") (error "Process cli not running: deleted
") (error "Process srv <127.0.0.1:PORT> not running: connection broken by remote peer
"))
(server-closes (("cli" "last words" t) ("cli" closed "connection broken by remote peer
" nil 256)) closed nil (error "Process cli not running: connection broken by remote peer
"))
(half-close t (("srv <127.0.0.1:PORT>" "request" t) ("srv <127.0.0.1:PORT>" closed "connection broken by remote peer
" nil 256) ("cli" closed "connection broken by remote peer
" nil 256)) closed closed (error "Process cli not running: connection broken by remote peer
") closed)
((coding nil) (utf-8-unix . utf-8-unix) (((97 195 169 10) nil) ((98 233 13 10 99) t)))
((coding utf-8-unix) (utf-8-unix . utf-8-unix) (((97 195 169 10) nil) ((98 233 13 10 99) t)))
((coding utf-8-dos) (utf-8-dos . utf-8-dos) (((97 195 169 13 10) nil) ((98 233 10 99) t)))
((coding (utf-8-unix . utf-8-dos)) (utf-8-unix . utf-8-dos) (((97 195 169 13 10) nil) ((98 233 13 10 99) t)))
((coding binary) (binary . binary) (((97 195 169 10) nil) ((98 195 169 13 10 99) nil)))
((coding no-conversion) (no-conversion . no-conversion) (((97 195 169 10) nil) ((98 195 169 13 10 99) nil)))
((coding latin-1) (iso-latin-1-dos . iso-latin-1-unix) (((97 233 10) nil) ((98 195 169 10 99) t)))
((coding (binary . utf-8-unix)) (binary . utf-8-unix) (((97 195 169 10) nil) ((98 195 169 13 10 99) nil)))
((coding raw-text-unix) (raw-text-unix . raw-text-unix) (((97 195 169 10) nil) ((98 195 169 13 10 99) nil)))
((coding (raw-text-unix . utf-8-unix)) (raw-text-unix . utf-8-unix) (((97 195 169 10) nil) ((98 195 169 13 10 99) nil)))
((coding raw-text-dos) (raw-text-dos . raw-text-dos) (((97 195 169 13 10) nil) ((98 195 169 10 99) nil)))
(split-utf-8 . "xあy")
(set-coding nil (latin-1 . utf-8-unix))
(large . t)
(replaced (("cli" "a" t) ("cli" closed "deleted
" nil 0)) ("b" 2) internal-default-process-filter internal-default-process-sentinel)
(log-function ("srv" "srv <127.0.0.1:PORT>" "accept from 127.0.0.1
") ("srv <127.0.0.1:PORT>" open "open from 127.0.0.1
" (open listen connect stop) 0))
