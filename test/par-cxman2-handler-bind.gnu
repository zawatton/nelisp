(handler-bind-normal error)
(handler-bind-edge 3)
(handler-bind-wrong (ERR wrong-type-argument (listp 17)))
