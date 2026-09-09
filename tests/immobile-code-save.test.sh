. ./subr.sh

run_sbcl <<EOF
#+x86-64
(when (member ':immobile-code sb-impl:+internal-features+) (exit :code 0))
(exit :code 2)
EOF
status=$?
if [ "$status" = 2 ]; then
    exit $EXIT_TEST_WIN
fi
check_status_maybe_lose "immobile-code feature check" "$status" 0 "supported"

use_test_subdirectory
tmpcore=$TEST_FILESTEM.core

# Unreachable bytes simulate a user VOP unknown to the disassembler.
# Such code must survive saving without speculative relocation fixups.
run_sbcl <<EOF
(defparameter *opaque-bytes*
  '(#x62 #x90 #x90 #x90 #x90 #x90 #x90
    #xe8 4 3 2 1     ; looks like a CALL to a relocation scanner
    #x8d 5 4 3 2 1)) ; looks like a RIP-relative LEA without a REX prefix
(in-package "SB-VM")
(define-vop (undecodable-code)
  (:generator 1
    (let ((end (gen-label)))
      (inst jmp end)
      (dolist (byte cl-user::*opaque-bytes*) (inst byte byte))
      (emit-label end))))
(in-package "CL-USER")
(let ((sb-c::*compile-to-memory-space* ':immobile))
  (compile 'saved-function
           '(lambda (x)
              (sb-sys:%primitive sb-vm::undecodable-code)
              (identity x))))
(assert (= (saved-function 42) 42))
(assert (not (sb-vm::collect-immobile-code-relocs)))
(assert (not (sb-vm::compute-code-signature (sb-kernel:fun-code-header #'saved-function)
                                            (sb-disassem:make-dstate nil))))
(save-lisp-and-die "$tmpcore")
EOF
check_status_maybe_lose "save undecodable code" $? 0 "saved"

run_sbcl_with_core "$tmpcore" <<EOF
(assert (= (saved-function 42) 42))
(let* ((fun #'saved-function)
       (sap (sb-vm:simple-fun-entry-sap fun)))
  (assert (sb-kernel:immobile-space-obj-p fun))
  (assert (search *opaque-bytes*
                  (loop for i below (sb-kernel:%simple-fun-text-len fun 0)
                        collect (sb-sys:sap-ref-8 sap i)))))
(exit :code $EXIT_LISP_WIN)
EOF
check_status_maybe_lose "reload undecodable code" $?

exit $EXIT_TEST_WIN
