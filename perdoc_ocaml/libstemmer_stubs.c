#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <string.h>
#include "libstemmer.h"

static void stemmer_finalize(value v) {
    struct sb_stemmer *stemmer = *((struct sb_stemmer **)Data_custom_val(v));
    if (stemmer != NULL) {
        sb_stemmer_delete(stemmer);
    }
}

static struct custom_operations stemmer_ops = {
    "stemmer",
    stemmer_finalize,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default
};

CAMLprim value caml_stemmer_new(value language_v) {
    CAMLparam1(language_v);
    CAMLlocal1(v);
    const char *language = String_val(language_v);
    struct sb_stemmer *stemmer = sb_stemmer_new(language, "UTF_8");
    if (stemmer == NULL) {
        caml_failwith("sb_stemmer_new: unknown language");
    }
    v = caml_alloc_custom(&stemmer_ops, sizeof(struct sb_stemmer *), 0, 1);
    *((struct sb_stemmer **)Data_custom_val(v)) = stemmer;
    CAMLreturn(v);
}

CAMLprim value caml_stemmer_stem(value stemmer_v, value word_v) {
    CAMLparam2(stemmer_v, word_v);
    CAMLlocal1(result);
    struct sb_stemmer *stemmer = *((struct sb_stemmer **)Data_custom_val(stemmer_v));
    const char *word = String_val(word_v);
    int len = caml_string_length(word_v);
    const sb_symbol *stemmed = sb_stemmer_stem(stemmer, (const sb_symbol *)word, len);
    if (stemmed == NULL) {
        caml_failwith("sb_stemmer_stem: out of memory");
    }
    int stemmed_len = sb_stemmer_length(stemmer);
    result = caml_alloc_string(stemmed_len);
    memcpy(Bytes_val(result), stemmed, stemmed_len);
    CAMLreturn(result);
}
