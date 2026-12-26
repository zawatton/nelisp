get-put (13 "Name: %v " 1 1)
link value "link widget"
widget-at t
character "
"
editable value ""
choice match t
put inherited (widget-field-validate my-validator my-validator)
value set "y"
delete ""
invalid type (error void-function (nil))
