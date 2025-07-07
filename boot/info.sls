;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; This file is a part of Loko Scheme, an R6RS Scheme system
;; Copyright © 2025 Vadym Kochan
#!r6rs

(library (loko boot info)
  (export
    boot-module?
    boot-module-name
    boot-module-arguments
    boot-module-address
    boot-module-size
    boot-module-command-line

    boot-meminfo?
    boot-meminfo-address
    boot-meminfo-size
    boot-meminfo-type

    boot-framebuffer?
    boot-framebuffer-address
    boot-framebuffer-pitch
    boot-framebuffer-width
    boot-framebuffer-height
    boot-framebuffer-bpp
    boot-framebuffer-type
    boot-framebuffer-color-info

    boot-info?
    boot-info-address
    boot-info-size
    boot-info-keep-in-memory?
    boot-info-command-line
    boot-info-environment-variables
    boot-info-boot-loader-name
    boot-info-modules
    boot-info-memory-map
    boot-info-framebuffer
    boot-info-acpi-address
    boot-info-acpi-size
    boot-info-acpi-old-address
    boot-info-acpi-old-size
    boot-info-efi-address
    boot-info-efi-size

    parse-boot-info)
  (import
    (rnrs)
    (loko system unsafe)
    (only (loko runtime utils) string-index))

(define-record-type boot-module
  (fields name arguments address size command-line))

(define-record-type boot-meminfo
  (fields address size type))

(define-record-type boot-framebuffer
  (fields address pitch width height bpp type color-info))

(define-record-type boot-info
  (fields address size keep-in-memory?
          command-line
          environment-variables
          boot-loader-name
          modules
          memory-map
          framebuffer
          acpi-address acpi-size acpi-old-address acpi-old-size
          efi-address efi-size))

(define-syntax define-const
  (syntax-rules ()
    ((_ name v)
     (define-syntax name (identifier-syntax v)))))

(define (copy-utf8z addr)
  (do ((end addr (fx+ end 1))
       (len 0 (fx+ len 1)))
      ((fxzero? (get-mem-u8 end))
       (do ((ret (make-bytevector len))
            (i (fx- end 1) (fx- i 1))
            (len (fx- len 1) (fx- len 1)))
           ((fx<=? len -1) ret)
         (bytevector-u8-set! ret len (get-mem-u8 i))))))

;; Parse the multiboot command line. Environment variables are
;; key=value before "--" and anything after is parsed as command line
;; arguments. Assumes that the very first item on the command line is
;; the name of the Multiboot binary.
;; Example:
;; (parse-command-line "./loko repl=no x -- arg1 arg2")
;; => (("repl" . "no") ("x" . ""))
;;    ("./loko" "arg1" "arg2")
(define (parse-command-line cmdline)
  (define (get-word p)
    (call-with-string-output-port
      (lambda (outp)
        (let lp ()
          (when (memv (lookahead-char p) '(#\space #\tab))
            (get-char p)
            (lp)))
        (let lp ()
          (let ((c (get-char p)))
            (unless (or (eof-object? c) (memv c '(#\space #\tab)))
              (put-char outp c)
              (lp)))))))
  (let ((p (open-string-input-port cmdline)))
    (let* ((cmdline0 (get-word p))
           (env (let lp ((var* '()))
                  (let ((str (get-word p)))
                    (if (or (string=? str "") (string=? str "--"))
                        (reverse var*)
                        (lp (cons (let ((idx (string-index str #\=)))
                                    (if (not idx)
                                        (cons str "")
                                        (cons (substring str 0 idx)
                                              (substring str (fx+ idx 1) (string-length str)))))
                                  var*))))))
           (cmdline (let lp ((var* '()))
                      (let ((str (get-word p)))
                        (if (string=? str "")
                            (reverse var*)
                            (lp (cons str var*)))))))
      (values env (cons cmdline0 cmdline)))))

(define (parse-boot-info id data)
  (cond
    ((eqv? id MULTIBOOT-V1-ID) (parse-boot-info-v1 data))
    ((eqv? id MULTIBOOT-V2-ID) (parse-boot-info-v2 data))
    (else (error 'parse-boot-info "Unsupported boot loader id" id))))

(define (mmap-type->symbol type)
  (case type
    ((1) 'usable)
    ((2) 'reserved)
    ((3) 'acpi-data)
    ((4) 'acpi-nvs)
    ((5) 'rom)
    ((6) 'ioapic)
    ((7) 'lapic)
    (else (cons 'e820 type))))

(define (parse-rgb-color-info addr)
  (list (get-mem-u8 (fx+ addr 0))
        (get-mem-u8 (fx+ addr 1))
        (get-mem-u8 (fx+ addr 2))
        (get-mem-u8 (fx+ addr 3))
        (get-mem-u8 (fx+ addr 4))
        (get-mem-u8 (fx+ addr 5))))

(define (parse-framebuffer-info addr)
  (let ((addr (fxior (get-mem-u32 (fx+ addr 0))
                     (fxarithmetic-shift-left
                       (get-mem-u32 (fx+ addr 4))
                       32)))
        (pitch (get-mem-u32 (+ addr 8)))
        (width (get-mem-u32 (+ addr 12)))
        (height (get-mem-u32 (+ addr 16)))
        (bpp (get-mem-u8 (+ addr 20)))
        (type (get-mem-u8 (+ addr 21))))
    (values addr pitch width height bpp type)))

(define (parse-boot-info-v1 data)
  (define (mbi-ref-u32 offset)
    (assert (fx<? offset (fx- 116 3)))
    (get-mem-u32 (fx+ data offset)))
  (define (mbi-ref-u8 offset)
    (assert (fx<? offset 116))
    (get-mem-u8 (fx+ data offset)))
  (define (multiboot-flag-set? flag)
    (not (fxzero? (fxand flag (mbi-ref-u32 MULTIBOOT-V1-FIELD-FLAGS)))))

  (let ((env-vars #f)
        (cmdl #f)
        (ldr-name #f)
        (mod-ls '())
        (mmap '())
        (fb #f))
    (when (multiboot-flag-set? MULTIBOOT-V1-INFO-CMDLINE)
      (let-values ([(env cmdline) (parse-command-line
                                  (utf8->string (copy-utf8z (mbi-ref-u32 MULTIBOOT-V1-FIELD-CMDLINE))))])
        (set! env-vars env)
        (set! cmdl cmdline)))
    (when (multiboot-flag-set? MULTIBOOT-V1-INFO-BOOT-LOADER-NAME)
      (set! ldr-name (utf8->string (copy-utf8z (mbi-ref-u32 MULTIBOOT-V1-FIELD-BOOT-LOADER-NAME)))))
    (when (multiboot-flag-set? MULTIBOOT-V1-INFO-MODULES)
      (do ((mods (mbi-ref-u32 MULTIBOOT-V1-FIELD-MODULES-COUNT))
           (addr (mbi-ref-u32 MULTIBOOT-V1-FIELD-MODULES-ADDR) (fx+ addr 16))
           (i 0 (fx+ i 1)))
          ((fx=? i mods))
        (let ((start (get-mem-u32 addr))
              (end (get-mem-u32 (fx+ addr 4)))
              (str (utf8->string (copy-utf8z (get-mem-u32 (fx+ addr 8))))))
          (let-values ([(_env cmdline) (parse-command-line str)])
            (set! mod-ls (cons (make-boot-module
                                 (car cmdline) (cdr cmdline)
                                 start (fx- end start)
                                 str)
                               mod-ls))))))
    ;; Parse the memory map.
    (when (multiboot-flag-set? MULTIBOOT-V1-INFO-MEMORY-MAP)
      ;; Parse the memory map.
      (let* ((len (mbi-ref-u32 MULTIBOOT-V1-FIELD-MMAP-LENGTH))
             (start (mbi-ref-u32 MULTIBOOT-V1-FIELD-MMAP-ADDR))
             (end (fx+ start len)))
        (define (size addr) (get-mem-u32 addr))
        (define (base addr)
          (bitwise-ior (get-mem-u32 addr)
                       (bitwise-arithmetic-shift-left (get-mem-u32 (fx+ addr 4)) 32)))
        (define (len addr)
          (bitwise-ior (get-mem-u32 (fx+ addr 8))
                       (bitwise-arithmetic-shift-left (get-mem-u32 (fx+ addr 12)) 32)))
        (define (type addr) (get-mem-u32 (fx+ addr 16)))
        ;; Parse all usable memory.
        (do ((addr start (fx+ addr (fx+ (size addr) 4))))
            ((fx>=? addr end))
          (let* ((saddr (fx+ addr 4))
                 (type (type saddr)))
            (when (eq? type 1)
              (set! mmap (append mmap (list (make-boot-meminfo (base saddr)
                                                               (len saddr)
                                                               'usable)))))))
        ;; And now parse all non-usable memory.
        (do ((addr start (fx+ addr (fx+ (size addr) 4))))
            ((fx>=? addr end))
          (let* ((saddr (fx+ addr 4))
                 (type (type saddr)))
            (unless (eqv? type 1)
              (set! mmap
                    (append mmap
                            (list (make-boot-meminfo
                                    (base saddr) (len saddr)
                                    (mmap-type->symbol type))))))))))

    ;; Parse the framebuffer information
    (when (multiboot-flag-set? MULTIBOOT-V1-INFO-FRAMEBUFFER)
       (let-values (((addr pitch width height bpp type) (parse-framebuffer-info (+ data MULTIBOOT-V1-FIELD-FRAMEBUFFER-ADDR))))
         (when (eqv? type MULTIBOOT-FRAMEBUFFER-TYPE-RGB)
           (let ((color-info (parse-rgb-color-info (fx+ data MULTIBOOT-V1-FIELD-FRAMEBUFFER-RED-FIELD-POSITION))))
             (set! fb (make-boot-framebuffer addr pitch width height bpp 'rgb color-info))))))
    (make-boot-info data 116 #f
                    cmdl env-vars ldr-name mod-ls mmap fb
                    ;; acpi
                    #f #f #f #f
                    ;; efi
                    #f #f)))

(define (parse-boot-info-v2 data)
  (define (mbi-ref-u32 offset)
    (get-mem-u32 (fx+ data offset)))
  (define (mbi-ref-u8 offset)
    (get-mem-u8 (fx+ data offset)))

  (let ((tot-size (mbi-ref-u32 0))
        (env-vars #f)
        (cmdl #f)
        (ldr-name #f)
        (mod-ls '())
        (mmap '())
        (fb #f)
        (acpi-old #f) (acpi-old-size #f)
        (acpi-new #f) (acpi-new-size #f)
        (efi-addr #f) (efi-size #f))
    ;; skip reserved field
    (let loop ((offset 8))
      (when (fx<? offset tot-size)
        (let ((tag-type (mbi-ref-u32 offset))
              (tag-size (mbi-ref-u32 (fx+ offset 4))))
          (when (not (eqv? tag-type 0))
            (cond
              ((eqv? tag-type MULTIBOOT2-INFO-CMDLINE)
               (let-values ([(env cmdline) (parse-command-line
                                             (utf8->string (copy-utf8z (+ data offset 8))))])
                 (set! env-vars env)
                 (set! cmdl cmdline)))

              ((eqv? tag-type MULTIBOOT2-INFO-BOOT-LOADER-NAME)
               (set! ldr-name (utf8->string (copy-utf8z (+ data offset 8)))))

              ((eqv? tag-type MULTIBOOT2-INFO-MMAP)
               (let* ((len (fx- tag-size 16))
                      (esize (mbi-ref-u32 (fx+ offset 8)))
                      (start (+ data offset 16))
                      (end (+ data offset tag-size)))
                 (define (size addr) esize)
                 (define (base addr)
                   (bitwise-ior (get-mem-u32 addr)
                                (bitwise-arithmetic-shift-left (get-mem-u32 (fx+ addr 4)) 32)))
                 (define (len addr)
                   (bitwise-ior (get-mem-u32 (fx+ addr 8))
                                (bitwise-arithmetic-shift-left (get-mem-u32 (fx+ addr 12)) 32)))
                 (define (type addr) (get-mem-u32 (fx+ addr 16)))
                 ;; Parse all usable memory.
                 (do ((addr start (fx+ addr (size addr))))
                     ((fx>=? addr end))
                   (let ((type (type addr)))
                     (when (eq? type 1)
                       (set! mmap (append mmap (list (make-boot-meminfo (base addr)
                                                                        (len addr)
                                                                        'usable)))))))
                 ;; And now parse all non-usable memory.
                 (do ((addr start (fx+ addr (size addr))))
                     ((fx>=? addr end))
                   (let ((type (type addr)))
                     (unless (eqv? type 1)
                       (set! mmap
                             (append mmap
                                     (list (make-boot-meminfo
                                             (base addr) (len addr)
                                             (mmap-type->symbol type))))))))))

              ((eqv? tag-type MULTIBOOT2-INFO-FRAMEBUFFER)
               (let-values (((addr pitch width height bpp type) (parse-framebuffer-info (+ data offset 8))))
                 (when (eqv? type MULTIBOOT-FRAMEBUFFER-TYPE-RGB)
                   (let ((color-info (parse-rgb-color-info (+ data offset 31))))
                     (set! fb (make-boot-framebuffer addr pitch width height bpp 'rgb color-info))))))

              ((eqv? tag-type MULTIBOOT2-INFO-MODULE)
               (let ((start (mbi-ref-u32 (fx+ offset 8)))
                     (end (mbi-ref-u32 (fx+ offset 12)))
                     (str (utf8->string (copy-utf8z (+ data offset 16)))))
                 (let-values ([(_env cmdline) (parse-command-line str)])
                   (set! mod-ls (cons (make-boot-module
                                        (car cmdline) (cdr cmdline)
                                        start (fx- end start)
                                        str)
                                      mod-ls)))))
              ((eqv? tag-type MULTIBOOT2-INFO-ACPI-OLD)
               (set! acpi-old (+ data offset 8))
               (set! acpi-old-size (fx- tag-size 8)))

              ((eqv? tag-type MULTIBOOT2-INFO-ACPI-NEW)
               (set! acpi-new (+ data offset 8))
               (set! acpi-new-size (fx- tag-size 8)))

              ((eqv? tag-type MULTIBOOT2-INFO-EFI64)
               (set! efi-addr (fxior (mbi-ref-u32 (fx+ offset 8))
                                     (fxarithmetic-shift-left
                                       (mbi-ref-u32 (fx+ offset 12))
                                       32)))
               (set! efi-size (fx- tag-size 16))) ))
          ;; next tag with 8-byte alignment
          (loop (fx+ offset (fxand (fx+ tag-size 7) (fxnot 7)))) )))
    (make-boot-info data tot-size 'keep
                    cmdl env-vars ldr-name mod-ls mmap fb
                    acpi-new acpi-new-size acpi-old acpi-old-size
                    efi-addr efi-size)))

(define MULTIBOOT-V1-ID #x2BADB002)
(define MULTIBOOT-V2-ID #x36D76289)

(define-const MULTIBOOT-V1-INFO-MEMORY           #b000000000001)
(define-const MULTIBOOT-V1-INFO-BOOT-DEVICE      #b000000000010)
(define-const MULTIBOOT-V1-INFO-CMDLINE          #b000000000100)
(define-const MULTIBOOT-V1-INFO-MODULES          #b000000001000)
(define-const MULTIBOOT-V1-INFO-SYMBOLS-A.OUT    #b000000010000)
(define-const MULTIBOOT-V1-INFO-SYMBOLS-ELF      #b000000100000)
(define-const MULTIBOOT-V1-INFO-MEMORY-MAP       #b000001000000)
(define-const MULTIBOOT-V1-INFO-DRIVES           #b000010000000)
(define-const MULTIBOOT-V1-INFO-CONFIG-TABLE     #b000100000000)
(define-const MULTIBOOT-V1-INFO-BOOT-LOADER-NAME #b001000000000)
(define-const MULTIBOOT-V1-INFO-APM-TABLE        #b010000000000)
(define-const MULTIBOOT-V1-INFO-VBE              #b100000000000)
(define-const MULTIBOOT-V1-INFO-FRAMEBUFFER     #b1000000000000)

;; Multiboot v1 information structure
(define-const MULTIBOOT-V1-FIELD-FLAGS            (* 4 0))
(define-const MULTIBOOT-V1-FIELD-MEMORY-LOWER     (* 4 1))
(define-const MULTIBOOT-V1-FIELD-MEMORY-UPPER     (* 4 2))
(define-const MULTIBOOT-V1-FIELD-BOOT-DEVICE      (* 4 3))
(define-const MULTIBOOT-V1-FIELD-CMDLINE          (* 4 4))
(define-const MULTIBOOT-V1-FIELD-MODULES-COUNT    (* 4 5))
(define-const MULTIBOOT-V1-FIELD-MODULES-ADDR     (* 4 6))
(define-const MULTIBOOT-V1-FIELD-ELF-SEC-NUM      (* 4 7))
(define-const MULTIBOOT-V1-FIELD-ELF-SEC-SIZE     (* 4 8))
(define-const MULTIBOOT-V1-FIELD-ELF-SEC-ADDR     (* 4 9))
(define-const MULTIBOOT-V1-FIELD-ELF-SEC-SHNDX    (* 4 10))
(define-const MULTIBOOT-V1-FIELD-MMAP-LENGTH      (* 4 11))
(define-const MULTIBOOT-V1-FIELD-MMAP-ADDR        (* 4 12))
(define-const MULTIBOOT-V1-FIELD-DRIVES-LENGTH    (* 4 13))
(define-const MULTIBOOT-V1-FIELD-DRIVES-ADDR      (* 4 14))
(define-const MULTIBOOT-V1-FIELD-CONFIG-TABLE     (* 4 15))
(define-const MULTIBOOT-V1-FIELD-BOOT-LOADER-NAME (* 4 16))
(define-const MULTIBOOT-V1-FIELD-APM-TABLE        (* 4 17))
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-ADDR   88)  ;u64
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-PITCH  96)
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-WIDTH  100)
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-HEIGHT 104)
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-BPP    108) ;u8
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-TYPE   109) ;u8
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-RED-FIELD-POSITION    110) ;u8
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-RED-MASK-SIZE         111) ;u8
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-GREEN-FIELD-POSITION  112) ;u8
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-GREEN-MASK-SIZE       113) ;u8
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-BLUE-FIELD-POSITION   114) ;u8
(define-const MULTIBOOT-V1-FIELD-FRAMEBUFFER-BLUE-MASK-SIZE        115) ;u8

(define-const MULTIBOOT-FRAMEBUFFER-TYPE-INDEXED  0)
(define-const MULTIBOOT-FRAMEBUFFER-TYPE-RGB      1)
(define-const MULTIBOOT-FRAMEBUFFER-TYPE-EGA-TEXT 2)

(define MULTIBOOT2-INFO-CMDLINE 1)
(define MULTIBOOT2-INFO-BOOT-LOADER-NAME 2)
(define MULTIBOOT2-INFO-MODULE 3)
(define MULTIBOOT2-INFO-BASIC-MEMINFO 4)
(define MULTIBOOT2-INFO-BOOTDEV 5)
(define MULTIBOOT2-INFO-MMAP 6)
(define MULTIBOOT2-INFO-VBE 7)
(define MULTIBOOT2-INFO-FRAMEBUFFER 8)
(define MULTIBOOT2-INFO-EFI32 11)
(define MULTIBOOT2-INFO-EFI64 12)
(define MULTIBOOT2-INFO-SMBIOS 13)
(define MULTIBOOT2-INFO-ACPI-OLD 14)
(define MULTIBOOT2-INFO-ACPI-NEW 15)
(define MULTIBOOT2-INFO-EFI-MMAP 17)
(define MULTIBOOT2-INFO-EFI-BS 18)
(define MULTIBOOT2-INFO-EFI32-IH 19)
(define MULTIBOOT2-INFO-EFI64-IH 20)
(define MULTIBOOT2-INFO-LOAD-BASE-ADDR 21)

)
