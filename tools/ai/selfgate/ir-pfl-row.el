;;; ir-pfl-row.el --- Font-lock a small Perl buffer with quote-like operators and here-documents -*- lexical-binding: t; -*-

(require 'perl-mode)

(defvar selfgate-sink)

(defconst selfgate-pfl-text
  (concat
   "#!/usr/bin/perl\nuse strict;\nuse warnings;\n\n"
   "my %h = (a => 1, b => 2);\nmy @l = qw(one two three);\nmy $s = 'it''s' . \"x $h{a} y\";\n\n"
   "sub total {\n    my ($x, $y) = @_;\n    # add them\n    return $x + $y;\n}\n\n"
   "foreach my $k (sort keys %h) {\n    if ($k =~ /^[a-z]+$/ && $h{$k} > 1) {\n"
   "        (my $t = $k) =~ s/a/b/g;\n        print \"key: $t\\n\";\n    }\n}\n\n"
   "my $text = <<\"END\";\nHello $s\n  and 'quotes' /slashes/\nEND\n\n"
   "my $re = qr{(\\w+)\\s*=\\s*(\\d+)}x;\nmy @m = ($text =~ m/$re/g);\n"
   "$s =~ tr/a-z/A-Z/;\nprint join(\",\", map { $_ * 2 } grep { $_ % 2 } 1 .. 10), \"\\n\";\n"
   "my $r = { list => [1, 2, 3], code => sub { return $_[0] ** 2 } };\n"
   "print total(1, 2), \"\\n\" unless @l > 5;\n__END__\nPod text here.\n"))

(defun selfgate-pfl (iterations)
  "Measure ITERATIONS font-lock passes over a synthetic Perl buffer."
  (with-temp-buffer
    (insert selfgate-pfl-text)
    (delay-mode-hooks (perl-mode))
    (font-lock-mode 1)
    (dotimes (_ iterations)
      (font-lock-flush)
      (font-lock-ensure)
      (setq selfgate-sink (get-text-property (point-min) 'face)))
    (when (> iterations 0)
      (goto-char (point-min))
      (search-forward "foreach")
      (unless (get-text-property (match-beginning 0) 'face)
        (error "Perl keyword was not fontified")))
    (princ "IR-ROW-COMPLETE\n")))
