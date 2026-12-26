(first listen open network (open listen connect stop))
(events ("srv <127.0.0.1:PORT>" open "open from 127.0.0.1
"))
(names "srv <127.0.0.1:PORT>" "cli" "srv")
(server-contact :service PORT :name "srv" :server t :sentinel par-nc--sentinel :local [127 0 0 1 PORT])
(client-contact :name "cli" :service PORT :sentinel par-nc--sentinel :remote [127 0 0 1 PORT] :local [127 0 0 1 PORT])
(keys (nil PORT) nil [127 0 0 1 PORT] [127 0 0 1 PORT] nil t)
(child ("127.0.0.1" PORT) (:service PORT :name "srv" :server nil :sentinel par-nc--sentinel :local [127 0 0 1 PORT] :host "127.0.0.1" :remote [127 0 0 1 PORT]) open (buffer "srv <127.0.0.1:PORT>"))
(after closed nil (("cli" closed "deleted
") ("srv <127.0.0.1:PORT>" closed "connection broken by remote peer
")) ("srv"))
(gone closed (("srv" closed "deleted
")) 0)
(twice)
(default . t)
(first listen open network (open listen connect stop))
(events ("srv <127.0.0.1:PORT>" open "open from 127.0.0.1
"))
(names "srv <127.0.0.1:PORT>" "cli" "srv")
(server-contact :service PORT :family ipv4 :name "srv" :server t :sentinel par-nc--sentinel :local [127 0 0 1 PORT])
(client-contact :name "cli" :service PORT :sentinel par-nc--sentinel :family ipv4 :host "127.0.0.1" :remote [127 0 0 1 PORT] :local [127 0 0 1 PORT])
(keys ("127.0.0.1" PORT) "127.0.0.1" [127 0 0 1 PORT] [127 0 0 1 PORT] nil t)
(child ("127.0.0.1" PORT) (:service PORT :family ipv4 :name "srv" :server nil :sentinel par-nc--sentinel :local [127 0 0 1 PORT] :host "127.0.0.1" :remote [127 0 0 1 PORT]) open (buffer "srv <127.0.0.1:PORT>"))
(after closed nil (("cli" closed "deleted
") ("srv <127.0.0.1:PORT>" closed "connection broken by remote peer
")) ("srv"))
(gone closed (("srv" closed "deleted
")) 0)
(twice)
(ipv4 . t)
(first listen open network (open listen connect stop))
(events ("srv <127.0.0.1:PORT>" open "open from 127.0.0.1
"))
(names "srv <127.0.0.1:PORT>" "cli" "srv")
(server-contact :service PORT :host local :name "srv" :server t :sentinel par-nc--sentinel :local [127 0 0 1 PORT])
(client-contact :name "cli" :service PORT :sentinel par-nc--sentinel :host local :remote [127 0 0 1 PORT] :local [127 0 0 1 PORT])
(keys (local PORT) local [127 0 0 1 PORT] [127 0 0 1 PORT] nil t)
(child ("127.0.0.1" PORT) (:service PORT :host "127.0.0.1" :name "srv" :server nil :sentinel par-nc--sentinel :local [127 0 0 1 PORT] :remote [127 0 0 1 PORT]) open (buffer "srv <127.0.0.1:PORT>"))
(after closed nil (("cli" closed "deleted
") ("srv <127.0.0.1:PORT>" closed "connection broken by remote peer
")) ("srv"))
(gone closed (("srv" closed "deleted
")) 0)
(twice)
(local-host . t)
(first listen open network (open listen connect stop))
(events ("srv <127.0.0.1:PORT>" open "open from 127.0.0.1
"))
(names "srv <127.0.0.1:PORT>" "cli" "srv")
(server-contact :service PORT :host "localhost" :family ipv4 :name "srv" :server t :sentinel par-nc--sentinel :local [127 0 0 1 PORT])
(client-contact :name "cli" :service PORT :sentinel par-nc--sentinel :host "localhost" :family ipv4 :remote [127 0 0 1 PORT] :local [127 0 0 1 PORT])
(keys ("localhost" PORT) "localhost" [127 0 0 1 PORT] [127 0 0 1 PORT] nil t)
(child ("127.0.0.1" PORT) (:service PORT :host "127.0.0.1" :family ipv4 :name "srv" :server nil :sentinel par-nc--sentinel :local [127 0 0 1 PORT] :remote [127 0 0 1 PORT]) open (buffer "srv <127.0.0.1:PORT>"))
(after closed nil (("cli" closed "deleted
") ("srv <127.0.0.1:PORT>" closed "connection broken by remote peer
")) ("srv"))
(gone closed (("srv" closed "deleted
")) 0)
(twice)
(name . t)
(first listen connect network (connect stop))
(events ("srv <127.0.0.1:PORT>" open "open from 127.0.0.1
") ("cli" open "open
"))
(names "srv <127.0.0.1:PORT>" "cli" "srv")
(server-contact :service PORT :family ipv4 :name "srv" :server t :sentinel par-nc--sentinel :local [127 0 0 1 PORT])
(client-contact :name "cli" :service PORT :sentinel par-nc--sentinel :host "localhost" :nowait t :remote [127 0 0 1 PORT] :local [127 0 0 1 PORT])
(keys ("localhost" PORT) "localhost" [127 0 0 1 PORT] [127 0 0 1 PORT] nil t)
(child ("127.0.0.1" PORT) (:service PORT :family ipv4 :name "srv" :server nil :sentinel par-nc--sentinel :local [127 0 0 1 PORT] :host "127.0.0.1" :remote [127 0 0 1 PORT]) open (buffer "srv <127.0.0.1:PORT>"))
(after closed nil (("cli" closed "deleted
") ("srv <127.0.0.1:PORT>" closed "connection broken by remote peer
")) ("srv"))
(gone closed (("srv" closed "deleted
")) 0)
(twice)
(nowait . t)
(service-string open [127 0 0 1 PORT] t)
(same-name "cli" "cli<1>" t)
(refused signalled file-error "make client process failed" "Connection refused" :name "x" :host "127.0.0.1" :service 1)
(refused-name signalled file-error "make client process failed" "Connection refused" :name "x" :host "localhost" :service 1 :family ipv4)
(no-process-left . 0)
(at-once connect (connect stop))
(refused-nowait failed nil (("x" failed "failed with code 111
")) ("127.0.0.1" 1) (error "Process x not running: failed with code 111
") (closed (("x" closed "deleted
"))))
(address-remote open (nil nil) [127 0 0 1 PORT])
(address-local listen [127 0 0 1 PORT] (nil PORT))
(bad-address signalled error "Malformed :address")
(busy-port signalled file-error "Cannot bind server socket" "Address already in use")
(plist-and-flags nil t t (a 1) (b 2 c 3) (a 1) 3 1 (buffer "par-nc-buf") t (buffer "par-nc-buf") nil nil (utf-8-unix . utf-8-unix) (utf-8-unix . utf-8-unix) nil nil internal-default-process-filter internal-default-process-sentinel)
(unix listen open (("srv <7>" open "open from -
")) ("srv <7>" "cli" "srv") (:family local :service "DIR/s" :name "srv" :server t :sentinel par-nc--sentinel :local "DIR/s") (:name "cli" :family local :service "DIR/s" :sentinel par-nc--sentinel :remote "DIR/s" :local "") (:family local :service "DIR/s" :name "srv" :server nil :sentinel par-nc--sentinel :local "DIR/s" :host t :remote "") (nil "DIR/s"))
(unix-in-use signalled file-error "Cannot bind server socket" "Address already in use")
(unix-missing signalled file-missing "make client process failed" "No such file or directory" :name "x" :family local :service "DIR/s")
(unix-host signalled file-missing "make client process failed" "No such file or directory" :name "x" :family local :host nil :service "DIR/s")
(unix-bad-service signalled wrong-type-argument stringp 3)
(error "nohost.invalid./80")
(error "127.0.0.1/no-such-service-name Servname not supported for ai_socktype")
(error "1.2.3.4/80 Address family for hostname not supported")
(error "Unknown address family")
(error "Unsupported connection type")
(wrong-type-argument stringp nil)
(wrong-type-argument stringp 42)
(wrong-type-argument stringp 3.5)
(error "‘:server’ is incompatible with ‘:nowait’")
(error "Missing :name keyword parameter")
