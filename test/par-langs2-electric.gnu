== emacs-lisp-mode
"(defun f (x)
  (when x
    (list \"a\" x)))" 42
"x = f()" 7
== c-mode
"int f(int x) {
  if (x > 0) {
    return a[x];
    
  }
  else
    return 0;
  
}
" 83
"x = f()" 7
== c++-mode
"class A {
  public:
  int f() const { return 1; }
  
};
namespace n {
  int x;
  
}
" 85
"x = f()" 7
== java-mode
"class A {
    void f(int x) {
	switch (x) {
	    case 1:
		g(\"s\", 'c');
		break;
		
	}
	
    }
    
}
" 103
"x = f()" 7
== python-mode
"def f(x):
    if x:
        return [x, {'a': (1)}]
    " 56
"x = f()" 7
== js-mode
"function f(x) {
    if (x) {
	return [x, {a: \"b\"}];
	
    }
    
}
" 68
"x = f()" 7
== sh-mode
"f() {
    if [ -n \"$1\" ]; then
	echo '$1'
    fi
    
}
" 57
"x = f()" 7
== perl-mode
"sub f {
    my ($x) = @_;
    if ($x) {
	print \"$x\\n\";
	
    }
    
}
" 71
"x = f()" 7
== ruby-mode
"def f(x)
  if x
    [x, {a: 'b'}]
  end
end
" 45
"x = f()" 7
== sql-mode
"select (a, 'b')
from t
where x = 1;
')" 37
"x = f()" 7
== css-mode
"a {
    color: rgb(1, 2, 3);
    content: \"x\";
    
}
" 55
"x = f()" 7
== mhtml-mode
"<div class=\"a\">
  <p>x</p>
</div>
" 35
"x = f()" 7
== nxml-mode
"<a b=\"c\">
  <d/>
</a>
" 23
"x = f()" 7
== makefile-gmake-mode
"all: a b
	echo $(CC) ${X}
" 27
"x = f()" 7
== awk-mode
"BEGIN {
    if (x) {
	print \"a\" (x)
	
    }
    
}
" 52
"x = f()" 7
== lisp-mode
"(defun f (x)
  (loop for i in x
	collect (list i \"s\")))" 56
"x = f()" 7

