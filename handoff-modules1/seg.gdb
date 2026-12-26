set pagination off
handle SIGSEGV nostop
break nl_apply_do_fset_w if 0
break bf_lh_attach_stream_entry
run
bt 8
c
bt 8
