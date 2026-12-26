running t
echo (:f 1.5 :n 3 :nil nil :no :json-false :o nil :s "a\"b
☃" :t t :v [1 [2] []])
large t
fail ERROR (jsonrpc-error "request id=3 failed:" (jsonrpc-error-code . -32001) (jsonrpc-error-message . "no luck") (jsonrpc-error-data :why "asked"))
async (:k 1) (:code -32001 :data (:why "asked") :message "no luck")
timeout t
timeout ERROR (jsonrpc-error "request id=7 failed:" (jsonrpc-error-message . "Timed out"))
events ((notification test/notified (:n 1)) (request test/ask (:q "x")))
seen ["test/echo" "test/echo" "test/fail" "test/echo" "test/fail" "test/never" "test/never" "test/note" "test/notifyMe" "test/seen"]
running nil shutdown

