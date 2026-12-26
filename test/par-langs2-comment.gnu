== elisp.el emacs-lisp-mode
vars ";" "" indent 40
";; ;; ^ (elisp-special-form font-lock-keyword-face)
;; ;;       ^ elisp-binding-variable
;; ;;           ^ elisp-free-variable
;;     (or cpa (ignore bar)))
;; ;;   ^ (elisp-special-form font-lock-keyword-face)
;;      ^ elisp-bound-variable
"
";; ^ (elisp-special-form font-lock-keyword-face)
;;       ^ elisp-binding-variable
;;           ^ elisp-free-variable
    (or cpa (ignore bar)))
;;   ^ (elisp-special-form font-lock-keyword-face)
;;      ^ elisp-bound-variable
"
"  ^ (elisp-special-form font-lock-keyword-face)
     ^ elisp-bound-variable
;;           ^ elisp-function
;;                  ^ elisp-bound-variable
"
"  ;; ^ (elisp-special-form font-lock-keyword-face)
  ;;    ^ elisp-bound-variable
;;           ^ elisp-function
;;                  ^ elisp-bound-variable
"
"    ;;       note^ elisp-binding-variable
" 17
"
"
"; alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
; nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
; alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
; nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
; alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
; nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== c.c c-mode
vars "/* " " */" indent 32
"/* it under the terms of the GNU General Public License as published by */
/* the Free Software Foundation, either version 3 of the License, or (at */
/* your option) any later version. */

/* GNU Emacs is distributed in the hope that it will be useful, */
but WITHOUT ANY WARRANTY; without even the implied warranty of
"
"it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or (at
your option) any later version.

GNU Emacs is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
"
"/* GNU Emacs is distributed in the hope that it will be useful, */
/* but WITHOUT ANY WARRANTY; without even the implied warranty of */
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.
"
"GNU Emacs is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.
"
"the Free Software Foundation, either version 3 of the License, or (atnote
" 73
"the Free Software Foundation, either version 3 of the License, or (atnote
"
"/* alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0 */
/* alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
   nu xi omicron pi rho sigma tau upsilon phi chi psi omega number
   1 */
/* alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2 */
"
== c2.c c-mode
vars "/* " " */" indent 32
"/* { */
/*   char c = 1000; /\\* a note and a warning *\\/ */
/*   int bla; */
/*   char c; if (bla == (void*)3); /\\* an error, and two warnings *\\/ */
/*   return c; */
}
"
"{
  char c = 1000; /* a note and a warning */
  int bla;
  char c; if (bla == (void*)3); /* an error, and two warnings */
  return c;
}
"
"/*   return c; */
/* } */
"
"  return c;
}
"
"  char c = 1000;		/* notea note and a warning */
" 39
"  char c = 1000;
"
"/* alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0 */
/* alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
   nu xi omicron pi rho sigma tau upsilon phi chi psi omega number
   1 */
/* alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2 */
"
== cpp.cpp c++-mode
vars "// " "" indent 32
"	// t = time ( NULL ) ;
	// if ( date != NULL )
	// 	delete date;
	// date = NULL;
	// if ( d == 0 && m == 0 && y == 0 ) //Explicitly called or default constructor hence leave it.
		return;
"
"	t = time ( NULL ) ;
	if ( date != NULL )
		delete date;
	date = NULL;
	if ( d == 0 && m == 0 && y == 0 ) //Explicitly called or default constructor hence leave it.
		return;
"
"	// if ( d == 0 && m == 0 && y == 0 ) //Explicitly called or default constructor hence leave it.
	// 	return;
	if ( d < 0 && m < 0 && d < 0 ) //Special instruction to initialize to today's value
		d=m=y=0;
"
"	if ( d == 0 && m == 0 && y == 0 ) //Explicitly called or default constructor hence leave it.
		return;
	if ( d < 0 && m < 0 && d < 0 ) //Special instruction to initialize to today's value
		d=m=y=0;
"
"	if ( date != NULL )	// note
" 39
"	if ( date != NULL )
"
"// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== java.java java-mode
vars "// " "" indent 32
"// it under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 3 of the License, or (at
// your option) any later version.

// GNU Emacs is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
"
"it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or (at
your option) any later version.

GNU Emacs is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
"
"// GNU Emacs is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.
"
"GNU Emacs is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.
"
"the Free Software Foundation, either version 3 of the License, or (atnote
" 73
"the Free Software Foundation, either version 3 of the License, or (atnote
"
"// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== python.py python-mode
vars "# " "" indent 32
"# # any later version.
# #
# # GNU Emacs is distributed in the hope that it will be useful,
# # but WITHOUT ANY WARRANTY; without even the implied warranty of
# # MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
"
"# any later version.
#
# GNU Emacs is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
"
"MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
"
"# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
"
"#note
" 5
"
"
"# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== js.js js-mode
vars "// " "" indent 32
"//     + 1;

// // Don't misinterpret \"const\"
// /const/

function test ()
"
"    + 1;

// Don't misinterpret \"const\"
/const/

function test ()
"
"
// function test ()
{
  return /[/]/.test ('/')     // (bug#19397)
"
"
function test ()
{
  return /[/]/.test ('/')     // (bug#19397)
"
"// note
" 7
"
"
"// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== js-chain.js js-mode
vars "// " "" indent 32
"
// // Chaining with multiple dots.
// let x = svg.selectAll().something()
//            .zzz;

// Nested chaining.
"
"
// Chaining with multiple dots.
let x = svg.selectAll().something()
           .zzz;

// Nested chaining.
"
"
Nested chaining.
let x = svg.selectAll(d3.svg.something()
                        .zzz);
"
"
// Nested chaining.
let x = svg.selectAll(d3.svg.something()
                        .zzz);
"
"// noteChaining with multiple dots.
" 7
"
"
"// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== sh.sh sh-mode
vars "# " "" indent 32
"
# myfun () {
#     for ((it=0; it<${limit}; ++it))
#     {
# 	echo \"whatever $it\"
    }
"
"
myfun () {
    for ((it=0; it<${limit}; ++it))
    {
	echo \"whatever $it\"
    }
"
"    # 	echo \"whatever $it\"
    # }
}

"
"	echo \"whatever $it\"
    }
}

"
"myfun () {			# note
" 38
"myfun () {
"
"# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== perl.pl perl-mode
vars "# " "" indent 32
"# find ({ wanted => sub {
#             return;
#         }, follow => 1 }, '/tmp');

# # qw(...) is a quoted list of words, so we can and should indent its content!
my @tutu = qw[
"
"find ({ wanted => sub {
            return;
        }, follow => 1 }, '/tmp');

# qw(...) is a quoted list of words, so we can and should indent its content!
my @tutu = qw[
"
"# # qw(...) is a quoted list of words, so we can and should indent its content!
# my @tutu = qw[
    tata
    titi
"
"# qw(...) is a quoted list of words, so we can and should indent its content!
my @tutu = qw[
    tata
    titi
"
"            return;		# note
" 38
"            return;
"
"# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== ruby.rb ruby-mode
vars "# " "" indent 32
"#   foo(<<~squiggly)
#   end
#   squiggly
# end

def foo
"
"  foo(<<~squiggly)
  end
  squiggly
end

def foo
"
"
# def foo
  %^bar^
end
"
"
def foo
  %^bar^
end
"
"  end                           # note
" 38
"  end
"
"# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== sql.sql sql-mode
vars "--" "" indent 32
"
-- CREATE TABLE book (
--     id          INTEGER PRIMARY KEY,
--     author_id   INTEGER REFERENCES author (id),
--     title       TEXT NOT NULL,
    price       NUMERIC(8, 2) CHECK (price > 0)
"
"
CREATE TABLE book (
    id          INTEGER PRIMARY KEY,
    author_id   INTEGER REFERENCES author (id),
    title       TEXT NOT NULL,
    price       NUMERIC(8, 2) CHECK (price > 0)
"
"    -- title       TEXT NOT NULL,
    -- price       NUMERIC(8, 2) CHECK (price > 0)
);

"
"    title       TEXT NOT NULL,
    price       NUMERIC(8, 2) CHECK (price > 0)
);

"
"CREATE TABLE book (		--note
" 38
"CREATE TABLE book (
"
"-- alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
-- nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
-- alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
-- nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
-- alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
-- nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== css.css css-mode
vars "/*" "*/" indent 32
"/* } */

/* body, html { */
/*   margin: 0; */
/*   font-family: \"Helvetica Neue\", Arial, sans-serif; */
  color: var(--accent);
"
"}

body, html {
  margin: 0;
  font-family: \"Helvetica Neue\", Arial, sans-serif;
  color: var(--accent);
"
"  /* font-family: \"Helvetica Neue\", Arial, sans-serif; */
  /* color: var(--accent); */
}

"
"  font-family: \"Helvetica Neue\", Arial, sans-serif;
  color: var(--accent);
}

"
"/* note */
" 7
"body, html {
"
"/* alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0 */
/* alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
   nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
   */
/* alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2 */
"
== scss.scss scss-mode
vars "// " "" indent 32
"    //     padding: 0;
    //     list-style: none;
    // }

    // li { display: inline-block; }

"
"        padding: 0;
        list-style: none;
    }

    li { display: inline-block; }

"
"    // li { display: inline-block; }

    a {
        display: block;
"
"    li { display: inline-block; }

    a {
        display: block;
"
"        list-style: none;	// note
" 39
"        list-style: none;
"
"// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== less.less less-css-mode
vars "//" "" indent 32
"//     display: @_var-starting-with-underscore;
// }

// .desktop-and-old-ie(@rules) {
//     @media screen and (min-width: 1200) { @rules(); }
    html.lt-ie9 &                       { @rules(); }
"
"    display: @_var-starting-with-underscore;
}

.desktop-and-old-ie(@rules) {
    @media screen and (min-width: 1200) { @rules(); }
    html.lt-ie9 &                       { @rules(); }
"
"    // @media screen and (min-width: 1200) { @rules(); }
    // html.lt-ie9 &                       { @rules(); }
}

"
"    @media screen and (min-width: 1200) { @rules(); }
    html.lt-ie9 &                       { @rules(); }
}

"
"}				//note
" 38
"}
"
"// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
// alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
// nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== html.html mhtml-mode
vars "<!-- " " -->" indent 32
"	<!--   if (true) { -->
	<!--   do not change; -->
	<!--   } -->
	<!-- </script> -->
	<!-- -\\-> -->

"
"	  if (true) {
	  do not change;
	  }
	</script>
	-->

"
"	<!-- -\\-> -->

	<style type=\"text/css\">
	  h1 {
"
"	-->

	<style type=\"text/css\">
	  h1 {
"
"	  do not change; <!-- note -->
" 34
"	  do not change;
"
"<!-- alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0 -->
<!-- alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1 -->
<!-- alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2 -->
"
== xml.xml nxml-mode
vars "<!--" "-->" indent 32
"<!-- the Free Software Foundation, either version 3 of the License, or -->
<!-- (at your option) any later version. -->

<!-- GNU Emacs is distributed in the hope that it will be useful, -->
<!-- but WITHOUT ANY WARRANTY; without even the implied warranty of -->
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
"
"the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

GNU Emacs is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
"
"<!-- but WITHOUT ANY WARRANTY; without even the implied warranty of -->
<!-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the -->
GNU General Public License for more details.

"
"but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

"
"(at your option) any later version. <!--note-->
" 44
"(at your option) any later version.
"
"<!-- alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0 -->
<!-- alpha beta gamma delta epsilon zeta eta theta iota kappa lambda
     mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega
     number 1 -->
<!-- alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2 -->
"
== Makefile makefile-gmake-mode
vars "#" "" indent 32
"#  emacs/src/gmalloc.c emacs/src/regex.h emacs/src/keyboard.c dostorture.c\\
#  machsyscalls.c machsyscalls.h fail.c a/b/b.c
# CPSRC=c.C abstract.C abstract.H cfront.H burton.cpp burton.cpp\\
#  functions.cpp MDiagArray2.h Pctest.h Range.h\\
#  screen.cpp screen.hpp conway.cpp conway.hpp clheir.cpp.gz clheir.hpp.gz fail.C
ELSRC=TAGTEST.EL emacs/lisp/progmodes/etags.el
"
" emacs/src/gmalloc.c emacs/src/regex.h emacs/src/keyboard.c dostorture.c\\
#  machsyscalls.c machsyscalls.h fail.c a/b/b.c
CPSRC=c.C abstract.C abstract.H cfront.H burton.cpp burton.cpp\\
#  functions.cpp MDiagArray2.h Pctest.h Range.h\\
#  screen.cpp screen.hpp conway.cpp conway.hpp clheir.cpp.gz clheir.hpp.gz fail.C
ELSRC=TAGTEST.EL emacs/lisp/progmodes/etags.el
"
"#  screen.cpp screen.hpp conway.cpp conway.hpp clheir.cpp.gz clheir.hpp.gz fail.C
# ELSRC=TAGTEST.EL emacs/lisp/progmodes/etags.el
ERLSRC=gs_dialog.erl lines.erl lists.erl
FORTHSRC=test-forth.fth
"
" screen.cpp screen.hpp conway.cpp conway.hpp clheir.cpp.gz clheir.hpp.gz fail.C
ELSRC=TAGTEST.EL emacs/lisp/progmodes/etags.el
ERLSRC=gs_dialog.erl lines.erl lists.erl
FORTHSRC=test-forth.fth
"
" machsyscalls.c machsyscalls.h fail.c a/b/b.c #note
" 51
" machsyscalls.c machsyscalls.h fail.c a/b/b.c
"
"# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== awk.awk awk-mode
vars "# " "" indent 32
"
# // {
#   if (imports && ++imports > 2)
#     {
#       if (!match ($0, /^End Imports$/))
	makefile_imports = makefile_imports \" \" $0
"
"
// {
  if (imports && ++imports > 2)
    {
      if (!match ($0, /^End Imports$/))
	makefile_imports = makefile_imports \" \" $0
"
"      # if (!match ($0, /^End Imports$/))
      # 	makefile_imports = makefile_imports \" \" $0
    }
  else if (!match ($0, /^End$/) && !match ($0, /^Building.+$/))
"
"      if (!match ($0, /^End Imports$/))
	makefile_imports = makefile_imports \" \" $0
    }
  else if (!match ($0, /^End$/) && !match ($0, /^Building.+$/))
"
"// {				# note
" 38
"// {
"
"# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
# alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
# nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== lisp.lisp lisp-mode
vars ";" "" indent 40
";; (in-package :shapes)

;; (defvar *count* 0
;;   \"Number of shapes made.\")

(defconstant +pi+ 3.14159d0)
"
"(in-package :shapes)

(defvar *count* 0
  \"Number of shapes made.\")

(defconstant +pi+ 3.14159d0)
"
"
;; (defconstant +pi+ 3.14159d0)

(defclass circle ()
"
"
(defconstant +pi+ 3.14159d0)

(defclass circle ()
"
";; note
" 7
"
"
"; alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
; nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
; alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
; nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
; alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
; nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"
== scheme.scm scheme-mode
vars ";" "" indent 40
"
;; (define a ;; #;(hello
;;   there)

;; (define a #;(hello
  there) 2)
"
"
(define a ;; #;(hello
  there)

(define a #;(hello
  there) 2)
"
";; (define a #;(hello
;;   there) 2)

(define a #;(hello
"
"(define a #;(hello
  there) 2)

(define a #;(hello
"
"(define a ;; note#;(hello
" 17
"(define a
"
"; alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
; nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 0
; alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
; nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 1
; alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu
; nu xi omicron pi rho sigma tau upsilon phi chi psi omega number 2
"

