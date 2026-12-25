;;; regexp-speed-generate.el --- GNU 31.1 regexp speed inputs -*- lexical-binding: t; -*-
;; Run from the repository root:
;; emacs-31.1 -Q --batch -l test/fixtures/regexp-speed-generate.el

(require 'image-file)

;; Image and image-adjacent formats.  Include shared prefixes and numeric
;; extensions to exercise the same trie paths as an image-extension list.
(let* ((words
        (split-string
         (concat
          "3g2 3gp 3gpp ai apng arw avci avcs avif bay bpg bmp brk bw cal cals "
          "cin cmyk cr2 cr3 crw cur cut dcm dcr dcx dds dib djv djvu dng dpx "
          "emf eps epsf ept erf exr fax ff fits fpx g3 g4 gif gpr hdr heic "
          "heics heif heifs hif icb icns ico iiq ima img j2c j2k jfif jif jng "
          "jp2 jpe jpeg jpg jpm jps jpt jxl k25 kdc kra lbm mdc mef miff mng "
          "mos mpo mrw nef nrw ora orf otb pam pbm pcd pcx pdb pef pfm pgm "
          "pic pict pix png pnm ppm psd psb psp ptx pxr qoi qtif raf ras raw "
          "rgb rgba rle rw2 rwl sgi six sixel sr2 srf srw sun svg svgz tga "
          "tif tiff vda vst wbmp wdp webp wmf x3f xbm xcf xpm xv yuv avifs "
          "b16 czi jph jpx lsm nd2 pse vsi xwd")))
       (modes (append auto-mode-alist
                      (mapcar (lambda (ext)
                                (cons (format "\\.%s\\'" ext) 'image-mode))
                              words))))
  (unless (= (length words) 150)
    (error "Expected 150 extension words, got %s" (length words)))
  (require 'tramp)
  (require 'epa-file)
  (epa-file-enable)
  (let ((data (list words modes file-name-handler-alist))
        (file-name-handler-alist nil)
        (print-length nil)
        (print-level nil))
    (with-temp-file "test/fixtures/regexp-speed-data.el"
      (insert ";;; regexp-speed-data.el --- generated fixture -*- lexical-binding: t; -*-\n")
      (prin1 (list 'setq 'regexp-speed-data (list 'quote data)) (current-buffer))
      (insert "\n"))))
