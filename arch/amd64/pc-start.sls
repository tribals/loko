;; -*- mode: scheme; coding: utf-8 -*-
;; SPDX-License-Identifier: EUPL-1.2+
;; This file is a part of Loko Scheme, an R6RS Scheme system
;; Copyright © 2019-2021 Gwen Weinholt
#!r6rs

;;; Loko multiboot image support

;; This brings up Loko in long mode on a bare PC. The image is mapped
;; to address #x200000 just like when running with an OS. The first
;; 4GB of memory is identity mapped. The code in here can only fail in
;; two ways: Either the bootloader is not multiboot compliant, or the
;; CPU does not support long mode. Errors are reported via the port
;; 80h debug port.

;; https://www.gnu.org/software/grub/manual/multiboot/multiboot.html
;; https://www.gnu.org/software/grub/manual/multiboot2/multiboot.html

(library (loko arch amd64 pc-start)
  (export
    image-header
    text-start text
    data)
  (import
    (loko config)
    (prefix (loko arch amd64 pc-interrupts) pc-interrupts:)
    (prefix (loko arch amd64 pc-paging) pc-paging:)
    (loko arch amd64 registers)
    (prefix (loko arch amd64 pc-segments) pc-segments:)
    (prefix (loko arch amd64 pc-syscalls) pc-syscalls:)
    (prefix (loko arch amd64 lib) lib:)
    (only (loko arch amd64 objects) immediate shift)
    (only (loko runtime context) CPU-VECTOR:CPU-NUMBER)
    (rnrs (6)))

;;; .text

(define PREFERRED-FRAMEBUFFER-WIDTH  1024)
(define PREFERRED-FRAMEBUFFER-HEIGHT 768)
(define PREFERRED-FRAMEBUFFER-DEPTH  32)

(define (multiboot-v1-header load-addr)
  (define MULTIBOOT-MAGIC #x1BADB002)
  (define MULTIBOOT-FLAGS (bitwise-ior
                             (bitwise-arithmetic-shift-left 1 16) ;non-ELF binary
                             (bitwise-arithmetic-shift-left 1 2) ;graphics
                             (bitwise-arithmetic-shift-left 1 1) ;memory map
                             (bitwise-arithmetic-shift-left 1 0))) ;page-align modules
  (define MULTIBOOT-CHECKSUM (bitwise-and (- (+ MULTIBOOT-MAGIC MULTIBOOT-FLAGS)) #xffffffff))
  `((%align 4)
    (%label multiboot-header)
    (%u32 ,MULTIBOOT-MAGIC ,MULTIBOOT-FLAGS ,MULTIBOOT-CHECKSUM)
    (%u32 multiboot-header ,load-addr bss bss-end multiboot:start)
    (%u32 0)
    (%u32 ,PREFERRED-FRAMEBUFFER-WIDTH)
    (%u32 ,PREFERRED-FRAMEBUFFER-HEIGHT)
    (%u32 ,PREFERRED-FRAMEBUFFER-DEPTH)))

(define (multiboot-v2-header load-addr)
  (define MULTIBOOT2-MAGIC #xE85250D6)
  (define MULTIBOOT2-I386-ARCH 0) ;; 32bit protected mode of i386

  (define MULTIBOOT2-FLAG-OPTIONAL 1)
  (define MULTIBOOT2-FLAG-REQUIRED 0)

  (define MULTIBOOT2-TAG-INFO 1)
  (define MULTIBOOT2-TAG-ADDRESS 2)
  (define MULTIBOOT2-TAG-ENTRY 3)
  (define MULTIBOOT2-TAG-FRAMEBUFFER 5)
  (define MULTIBOOT2-TAG-CONSOLE-FLAGS 4)
  (define MULTIBOOT2-TAG-MODULE-PAGE-ALIGN 6)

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

  `((%align 8)
    (%label multiboot2-header-begin)
    (%u32 ,MULTIBOOT2-MAGIC)
    (%u32 ,MULTIBOOT2-I386-ARCH)
    ;; size
    (%u32 (- multiboot2-header-end multiboot2-header-begin))
    ;; checksum
    (%u32 (- #x100000000 (+ ,MULTIBOOT2-MAGIC (- multiboot2-header-end multiboot2-header-begin))))

    ;; Info
    (%label multiboot2-info-tag-begin)
    (%u16 ,MULTIBOOT2-TAG-INFO)
    (%u16 ,MULTIBOOT2-FLAG-REQUIRED)
    (%u32 (- multiboot2-info-tag-end multiboot2-info-tag-begin))
    (%u32 ,MULTIBOOT2-INFO-MMAP)
    (%u32 ,MULTIBOOT2-INFO-CMDLINE)
    (%u32 ,MULTIBOOT2-INFO-MODULE)
    (%u32 ,MULTIBOOT2-INFO-FRAMEBUFFER)
    (%u32 ,MULTIBOOT2-INFO-ACPI-OLD)
    (%u32 ,MULTIBOOT2-INFO-ACPI-NEW)
    (%u32 ,MULTIBOOT2-INFO-EFI64)
    (%label multiboot2-info-tag-end)
    (%u32 0) ;; pad

    ;; Address tag
    (%label multiboot2-addr-tag-begin)
    (%u16 ,MULTIBOOT2-TAG-ADDRESS)
    (%u16 ,MULTIBOOT2-FLAG-REQUIRED)
    (%u32 (- multiboot2-addr-tag-end multiboot2-addr-tag-begin))
    (%u32 multiboot2-header-begin ,load-addr)
    (%u32 bss bss-end)
    (%label multiboot2-addr-tag-end)

    ;; Entry tag
    (%label multiboot2-entry-tag-begin)
    (%u16 ,MULTIBOOT2-TAG-ENTRY)
    (%u16 ,MULTIBOOT2-FLAG-REQUIRED)
    (%u32 (- multiboot2-entry-tag-end multiboot2-entry-tag-begin))
    (%u32 multiboot:start)
    (%label multiboot2-entry-tag-end)
    (%u32 0) ;; pad

    ;; Framebuffer
    (%label multiboot2-framebuf-tag-begin)
    (%u16 ,MULTIBOOT2-TAG-FRAMEBUFFER)
    (%u16 ,MULTIBOOT2-FLAG-REQUIRED)
    (%u32 (- multiboot2-framebuf-tag-end multiboot2-framebuf-tag-begin))
    (%u32 ,PREFERRED-FRAMEBUFFER-WIDTH)
    (%u32 ,PREFERRED-FRAMEBUFFER-HEIGHT)
    (%u32 ,PREFERRED-FRAMEBUFFER-DEPTH)
    (%label multiboot2-framebuf-tag-end)
    (%u32 0) ;; pad

    ;; Modules page align
    (%u16 ,MULTIBOOT2-TAG-MODULE-PAGE-ALIGN)
    (%u16 ,MULTIBOOT2-FLAG-REQUIRED)
    (%u32 8)

    ;; Flags
    (%u16 ,MULTIBOOT2-TAG-CONSOLE-FLAGS)
    (%u16 ,MULTIBOOT2-FLAG-OPTIONAL)
    (%u32 12)
    (%u32 1)
    (%u32 0) ;; pad

    ;; End tag
    (%u16 0)
    (%u16 0)
    (%u32 8)
    (%label multiboot2-header-end)))

;; This header does not need to be at the exact beginning of the file.
(define (image-header load-addr)
  `((%mode 32)
    (jmp multiboot:start)

    ;; Multiboot version 1 header.
    ,@(multiboot-v1-header load-addr)

    ;; Multiboot version 2 header.
    ,@(multiboot-v2-header load-addr)
    (%mode 64)))

;; This is at the very start of the binary image. Its job is to make
;; a multiboot image, and before entering scheme-start, set up the
;; basic environment. Runs without a stack.
(define (text-start)
  (define ok-bootloader '#(pc good-bootloader))
  (define error-bootloader '#(pc bad-bootloader))
  (define error-cpu '#(pc bad-cpu))
  (define stop '#(pc stop))
  (define stop-end '#(pc stop-end))
  (define reload-cs32 '#(pc reload-cs32))
  `((%mode 32)
    (%label multiboot:start multiboot:start64)
    ;; eax: multiboot magic, ebx: multiboot information structure
    (cmp eax #x2BADB002) ;; multiboot?
    (je ,ok-bootloader)
    (cmp eax #x36D76289) ;; multiboot2?
    (je ,ok-bootloader)
    (jmp ,error-bootloader)
    (%label ,ok-bootloader)
    ;; esi was choosen because edx is used by pc-paging:text
    (mov esi eax)
    (mov al #x00) (out #x80 al)         ;PORT80h

    ;; Set a temporary GDT with a 32/64-bit code segment
    (lgdt (mem+ gdtr32))
    (jmpf (far #x18 ,reload-cs32))      ;load cs
    (%label ,reload-cs32)
    (mov eax #x10)
    (mov ds ax)
    (mov es ax)
    (mov fs ax)
    (mov gs ax)
    (mov ss ax)
    (%comm idtr-dummy 6 2)
    (lidt (mem+ idtr-dummy))            ;interrupt -> triple fault

    ;; Switch to long mode
    (mov eax ,(CR4 PAE #|DE MCE PCE|# OSFXSR #|OSXMMEXCPT|#))
    (mov cr4 eax)      ;activate PAE and SSE

    ,@(pc-paging:text)                  ;load IA32_PAT

    (mov eax pml4)
    (mov cr3 eax)                       ;level 4 page map table

    (mov ecx ,(MSR IA32_EFER))
    (rdmsr)
    (or eax ,(EFER LME NXE))
    (wrmsr)                             ;enable long mode, etc

    (mov eax cr0)
    (or eax ,(CR0 PG WP AM MP NE))
    (and eax ,(bitwise-not (CR0 CD NW)))
    (mov cr0 eax)                       ;enable paging, etc

    ;; The next instruction must be a branch, AMD says. The previous
    ;; instruction enabled long mode. The CPU is still in a 32-bit
    ;; code segment, so now do a far jump to 64-bit mode. Uses the
    ;; 32-bit GDT.
    (jmpf (far ,pc-segments:code-PL0 multiboot:start64))

;;; 64-bit start up
    (%mode 64)
    (%align 8)
    (%label multiboot:start64 ,stop)
    (mov al #x03) (out #x80 al)         ;PORT80h

    ;; Initialize architectural procedures
    (mov (mem64+ *debug-put-u8) multiboot:debug-put-u8)
    (mov (mem64+ *panic) multiboot:panic)

    ;; Save multiboot information structure and set the boot loader
    ;; type. RBX is live until here.
    (sal rbx ,(shift 'fixnum))
    (mov (mem64+ boot-loader-data) rbx)
    ;; Save boot loader magic
    (sal rsi ,(shift 'fixnum))
    (mov (mem64+ boot-loader-id) rsi)
    (mov rax ,(immediate 'multiboot))
    (mov (mem64+ boot-loader-type) rax)

    ;; Get a per-CPU vector as FS and RAX, CPU number as RBX. The
    ;; supervisor-equivalent go to GS.
    ,@(lib:text-allocate-per-cpu-vector stop)
    (mov ecx ,(MSR IA32_FS_BASE))
    (xor edx edx)
    (wrmsr)
    (mov ecx ,(MSR IA32_KERNEL_GS_BASE))
    (mov edx (>> ,pc-segments:supervisor-addr 32))
    (wrmsr)

    ;; Setup/reload all other segments
    (lgdt (mem+ gdtr-table (* rbx 2)))
    (mov ax ,pc-segments:data-PL0)
    (mov ss ax)
    (xor eax eax)                       ;null selector
    (mov ds ax)
    (mov es ax)
    (lldt ax)                           ;no LDT
    (mov eax ,pc-segments:task)
    (ltr ax)                            ;load TSS via GDT
    (lidt (mem+ idtr))
    (fninit)

    ;; Enable the syscall interface
    ,@(pc-syscalls:text-initialize-syscalls)

    ;; RCX->RIP, R11->RFLAGS, IA32_STAR[63:48]+16->CS,
    ;; IA32_STAR[63:48]+8->SS. Go to CPL=3.
    (mov ecx scheme-init)
    (mov r11d ,(bitwise-ior (RFLAGS-IOPL 3)
                            (RFLAGS #;IF AC)))
    (sysretq)

;;; Error handling

    ;; Error handlers for when it's not possible to get to
    ;; scheme-init. Can run from 32-bit or 64-bit modes.
    (%label ,error-bootloader)
    (mov al #x01) (out #x80 al)         ;PORT80h
    (jmp ,stop)
    (%label ,error-cpu)
    (mov al #x02) (out #x80 al)         ;PORT80h
    (jmp ,stop)

    (%label ,stop)
    (hlt)
    (jmp ,stop)))

;;; Standard library

(define (text)
  ;; Early debugging output. Input in edi.
  (define return '#(debug-put-u8 return))
  (define wait-thr '#(debug-put-u8 wait-thr))
  `((%mode 64)
    (%align 8)
    (%label multiboot:debug-put-u8)
    ;; serial output
    (mov dx ,(+ #x3f8 5))
    (%label ,wait-thr)
    (in al dx)                          ;LSR
    (test al #b100000)
    (jz ,wait-thr)
    (mov dx #x3f8)
    (mov eax edi)
    (out dx al)                         ;THB
    (cmp al ,(char->integer #\linefeed))
    (jne ,return)
    (mov al ,(char->integer #\return))
    (out dx al)
    (%label ,return)
    (ret)

    (%align 8)
    (%label multiboot:panic)
    (mov al #x50) (out #x80 al)         ;PORT80h
    (jmp multiboot:panic)

    ,@(pc-interrupts:text)
    ,@(pc-syscalls:text)))

;;; .data

(define (data)
  `((%utf8z "This Scheme program runs on multiboot/amd64")
    ,@(pc-interrupts:data)
    ,@(pc-segments:data (config-max-cpus))
    ,@(pc-paging:data))))
