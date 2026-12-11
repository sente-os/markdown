// PDF-Writer for file.ml: a file, its fonts and pages, and the pictures the
// system reads that PDF-Writer does not.

#include <BitmapStream.h>
#include <File.h>
#include <Bitmap.h>
#include <TranslationUtils.h>
#include <TranslatorFormats.h>
#include <TranslatorRoster.h>

#include <unistd.h>

#include <string>
#include <utility>
#include <vector>

#include <DictionaryContext.h>
#include <DocumentContextExtenderAdapter.h>
#include <PDFPage.h>
#include <PDFUsedFont.h>
#include <PDFWriter.h>
#include <PageContentContext.h>

#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

namespace {

// A bookmark, its page known once that is written.
struct Heading {
  int level;
  std::string title;
  double at;
  ObjectIDType page;
};

// Names the bookmarks in the file's catalogue.
struct Catalogue : DocumentContextExtenderAdapter {
  ObjectIDType outlines = 0;

  PDFHummus::EStatusCode OnCatalogWrite(CatalogInformation *,
                                        DictionaryContext *catalogue,
                                        ObjectsContext *,
                                        PDFHummus::DocumentContext *) override {
    catalogue->WriteKey("Outlines");
    catalogue->WriteNewObjectReferenceValue(outlines);
    return PDFHummus::eSuccess;
  }
};

struct Document {
  Catalogue catalogue;  // Before the writer, which names it, so gone after.
  PDFWriter writer;
  std::vector<PDFUsedFont *> fonts;
  std::vector<std::string> made;  // Pictures written for it, gone with it.
  PDFPage *page = nullptr;
  PageContentContext *content = nullptr;
  // The page's, written once its content is whole: PDF-Writer puts a link in
  // the file where it is, in the midst of the content otherwise.
  std::vector<std::pair<std::string, PDFRectangle>> links;
  std::vector<Heading> headings;  // The file's, in order.
  size_t placed = 0;              // How many are of pages written.

  ~Document() {
    for (const std::string &file : made) unlink(file.c_str());
  }
};

Document *&Of(value v) { return *static_cast<Document **>(Data_custom_val(v)); }

void Finalize(value v) { delete Of(v); }

custom_operations sOperations = {
    "sente.pdf",
    Finalize,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default,
};

bool IsGood(PDFHummus::EStatusCode code) { return code == PDFHummus::eSuccess; }

PDFRectangle Rectangle(value frame) {
  // In order: left, top, right, bottom.
  return PDFRectangle(Double_flat_field(frame, 0), Double_flat_field(frame, 3),
                      Double_flat_field(frame, 2), Double_flat_field(frame, 1));
}

// A picture as a PNG beside the system's temporary files, or nothing.
std::string AsPNG(const char *path) {
  BBitmap *bitmap = BTranslationUtils::GetBitmapFile(path);
  if (bitmap == nullptr) return "";
  BBitmapStream stream(bitmap);  // Its own now.
  char made[] = "/tmp/pdf-picture-XXXXXX";
  int fd = mkstemp(made);
  if (fd < 0) return "";
  close(fd);
  BFile file(made, B_WRITE_ONLY | B_ERASE_FILE);
  if (BTranslatorRoster::Default()->Translate(&stream, nullptr, nullptr, &file,
                                              B_PNG_FORMAT) != B_OK) {
    unlink(made);
    return "";
  }
  return made;
}

// JPEG is kept as it is.
bool IsJPEG(const char *path) {
  unsigned char start[3];
  BFile file(path, B_READ_ONLY);
  return file.Read(start, 3) == 3 && start[0] == 0xff && start[1] == 0xd8 &&
         start[2] == 0xff;
}

// The headings as the file's bookmarks, each under the last of a level above
// its own. The first of the items is the tree's root.
void WriteOutlines(Document *document) {
  struct Item {
    ObjectIDType id;
    size_t parent = 0, previous = 0, next = 0, first = 0, last = 0;
    size_t below = 0;
  };
  ObjectsContext &file = document->writer.GetObjectsContext();
  std::vector<Item> items(document->headings.size() + 1);
  for (Item &item : items)
    item.id = file.GetInDirectObjectsRegistry().AllocateNewObjectID();
  std::vector<size_t> open = {0};
  for (size_t i = 1; i < items.size(); i++) {
    while (open.size() > 1 && document->headings[open.back() - 1].level >=
                                  document->headings[i - 1].level)
      open.pop_back();
    Item &parent = items[open.back()];
    items[i].parent = open.back();
    items[i].previous = parent.last;
    if (parent.last != 0)
      items[parent.last].next = i;
    else
      parent.first = i;
    parent.last = i;
    for (size_t above : open) items[above].below++;
    open.push_back(i);
  }
  for (size_t i = 0; i < items.size(); i++) {
    const Item &item = items[i];
    file.StartNewIndirectObject(item.id);
    DictionaryContext *entry = file.StartDictionary();
    auto refer = [&](const char *key, size_t to) {
      if (to == 0) return;
      entry->WriteKey(key);
      entry->WriteNewObjectReferenceValue(items[to].id);
    };
    if (i == 0) {
      entry->WriteKey("Type");
      entry->WriteNameValue("Outlines");
    } else {
      const Heading &heading = document->headings[i - 1];
      PDFTextString title;
      title.FromUTF8(heading.title);
      entry->WriteKey("Title");
      entry->WriteLiteralStringValue(title.ToString());
      entry->WriteKey("Parent");
      entry->WriteNewObjectReferenceValue(items[item.parent].id);
      entry->WriteKey("Dest");
      file.StartArray();
      file.WriteNewIndirectObjectReference(heading.page);
      file.WriteName("XYZ");
      file.WriteKeyword("null");
      file.WriteDouble(heading.at);
      file.WriteKeyword("null");
      file.EndArray(eTokenSeparatorEndLine);
    }
    refer("Prev", item.previous);
    refer("Next", item.next);
    refer("First", item.first);
    refer("Last", item.last);
    if (item.below > 0) {
      entry->WriteKey("Count");
      entry->WriteIntegerValue(item.below);
    }
    file.EndDictionary(entry);
    file.EndIndirectObject();
  }
  document->catalogue.outlines = items[0].id;
  document->writer.GetDocumentContext().AddDocumentContextExtender(
      &document->catalogue);
}

}  // namespace

extern "C" {

value pdf_create(value path, value title) {
  CAMLparam2(path, title);
  CAMLlocal1(result);
  Document *document = new Document;
  if (!IsGood(document->writer.StartPDF(String_val(path), ePDFVersion17))) {
    delete document;
    CAMLreturn(Val_none);
  }
  document->writer.GetDocumentContext()
      .GetTrailerInformation()
      .GetInfo()
      .Title.FromUTF8(String_val(title));
  result = caml_alloc_custom(&sOperations, sizeof(Document *), 0, 1);
  Of(result) = document;
  CAMLreturn(caml_alloc_some(result));
}

value pdf_font(value file, value path) {
  CAMLparam2(file, path);
  Document *document = Of(file);
  if (document == nullptr) CAMLreturn(Val_none);
  PDFUsedFont *font = document->writer.GetFontForFile(String_val(path));
  if (font == nullptr || !font->IsValid()) CAMLreturn(Val_none);
  document->fonts.push_back(font);
  CAMLreturn(caml_alloc_some(Val_int(document->fonts.size() - 1)));
}

value pdf_advance(value file, value font, value character) {
  CAMLparam3(file, font, character);
  Document *document = Of(file);
  if (document == nullptr) CAMLreturn(Val_none);
  PDFUsedFont *used = document->fonts[Int_val(font)];
  GlyphUnicodeMappingList glyphs;
  if (!IsGood(used->TranslateStringToGlyphs(String_val(character), glyphs)) ||
      glyphs.empty() || glyphs.front().mGlyphCode == 0)
    CAMLreturn(Val_none);
  UIntList glyph(1, glyphs.front().mGlyphCode);
  CAMLreturn(caml_alloc_some(
      caml_copy_double(used->CalculateTextAdvance(glyph, 1000) / 1000)));
}

value pdf_picture(value file, value path) {
  CAMLparam2(file, path);
  CAMLlocal1(result);
  Document *document = Of(file);
  if (document == nullptr) CAMLreturn(Val_none);
  std::string from = String_val(path);
  if (!IsJPEG(from.c_str())) {
    from = AsPNG(from.c_str());
    if (from.empty()) CAMLreturn(Val_none);
    document->made.push_back(from);
  }
  DoubleAndDoublePair size = document->writer.GetImageDimensions(from);
  if (size.first <= 0 || size.second <= 0) CAMLreturn(Val_none);
  result = caml_alloc_tuple(3);
  Store_field(result, 0, caml_copy_string(from.c_str()));
  Store_field(result, 1, caml_copy_double(size.first));
  Store_field(result, 2, caml_copy_double(size.second));
  CAMLreturn(caml_alloc_some(result));
}

value pdf_begin_page(value file, value width, value height) {
  Document *document = Of(file);
  if (document == nullptr) return Val_unit;
  document->page = new PDFPage();
  document->page->SetMediaBox(
      PDFRectangle(0, 0, Double_val(width), Double_val(height)));
  document->content =
      document->writer.StartPageContentContext(document->page);
  return Val_unit;
}

value pdf_code(value file, value code) {
  Document *document = Of(file);
  return Val_bool(document != nullptr && document->content != nullptr &&
                  IsGood(document->content->WriteFreeCode(String_val(code))));
}

value pdf_words(value file, value font, value look, value text) {
  Document *document = Of(file);
  if (document == nullptr || document->content == nullptr) return Val_false;
  value at = Field(look, 0);
  AbstractContentContext::TextOptions options(
      document->fonts[Int_val(font)], Double_val(Field(look, 1)),
      AbstractContentContext::eRGB, Int_val(Field(look, 2)));
  document->content->WriteText(Double_flat_field(at, 0),
                               Double_flat_field(at, 1), String_val(text),
                               options);
  return Val_true;
}

value pdf_show(value file, value path, value frame) {
  Document *document = Of(file);
  if (document == nullptr || document->content == nullptr) return Val_false;
  PDFRectangle to = Rectangle(frame);
  AbstractContentContext::ImageOptions options;
  options.transformationMethod = AbstractContentContext::eFit;
  options.boundingBoxWidth = to.UpperRightX - to.LowerLeftX;
  options.boundingBoxHeight = to.UpperRightY - to.LowerLeftY;
  options.fitProportional = true;
  options.fitPolicy = AbstractContentContext::eAlways;
  return Val_bool(IsGood(document->content->DrawImage(
      to.LowerLeftX, to.LowerLeftY, String_val(path), options)));
}

value pdf_link(value file, value address, value frame) {
  Document *document = Of(file);
  if (document == nullptr) return Val_false;
  document->links.emplace_back(String_val(address), Rectangle(frame));
  return Val_true;
}

value pdf_heading(value file, value level, value title, value at) {
  Document *document = Of(file);
  if (document != nullptr)
    document->headings.push_back(
        {Int_val(level), String_val(title), Double_val(at), 0});
  return Val_unit;
}

value pdf_end_page(value file) {
  Document *document = Of(file);
  if (document == nullptr || document->page == nullptr) return Val_false;
  bool good =
      IsGood(document->writer.EndPageContentContext(document->content));
  for (const auto &[address, frame] : document->links)
    good = IsGood(document->writer.AttachURLLinktoCurrentPage(address, frame)) && good;
  document->links.clear();
  EStatusCodeAndObjectIDType written =
      document->writer.WritePageReleaseAndReturnPageID(document->page);
  good = IsGood(written.first) && good;
  for (; document->placed < document->headings.size(); document->placed++)
    document->headings[document->placed].page = written.second;
  document->page = nullptr;
  document->content = nullptr;
  return Val_bool(good);
}

value pdf_close(value file) {
  Document *document = Of(file);
  if (document == nullptr) return Val_false;
  if (!document->headings.empty()) WriteOutlines(document);
  bool good = IsGood(document->writer.EndPDF());
  delete document;
  Of(file) = nullptr;
  return Val_bool(good);
}

}  // extern "C"
