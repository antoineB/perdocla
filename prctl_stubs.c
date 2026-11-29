#include <caml/mlvalues.h>
#include <caml/fail.h>
#include <sys/prctl.h>

/* Prevent core dumps and ptrace attach by non-root processes, so that
   secrets held in memory (master key, derived keys) cannot be extracted. */
value caml_prctl_set_not_dumpable(value unit) {
    (void)unit;
    if (prctl(PR_SET_DUMPABLE, 0) != 0) {
        caml_failwith("prctl(PR_SET_DUMPABLE, 0) failed");
    }
    return Val_unit;
}
