// What PDF-Writer is off Haiku, where there is nothing to call: it links, so
// the Mac builds and lints all that needs no Haiku, and a call says so.

#include <caml/fail.h>
#include <caml/mlvalues.h>

#define NOT_HERE(name) \
  value name(value unused) { caml_failwith(#name ": only on Haiku"); }

NOT_HERE(pdf_create)
NOT_HERE(pdf_font)
NOT_HERE(pdf_advance)
NOT_HERE(pdf_picture)
NOT_HERE(pdf_begin_page)
NOT_HERE(pdf_code)
NOT_HERE(pdf_words)
NOT_HERE(pdf_show)
NOT_HERE(pdf_link)
NOT_HERE(pdf_heading)
NOT_HERE(pdf_end_page)
NOT_HERE(pdf_close)
