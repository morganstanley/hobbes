/*
 * The group LeanWwwText: has the model of the text functions of hi's web
 * server (lean/HobbesCore/WwwText.lean) checked against the functions
 * themselves (bin/hi/www.C and bin/hi/www.H, with str::lsplit and
 * str::relativePathInRoot of lib/hobbes/util/str.C under them).
 *
 * With HOBBES_LEAN_WWWTEXT naming a file, it calls each function on texts
 * made by hand and at random and writes a line for each call,
 *
 *   u IN OUT     urlDecode
 *   h IN OUT     htmlEncode
 *   j IN OUT     jsEscape
 *   s IN A B     str::lsplit(IN, "?"), which splits a request's document
 *   g IN 0|1     isWebEvalRequest of a request for the document IN
 *   p IN OUT|!   wwwRequestPath: the relative path looked for, or "!" refused
 *   x IN 0|1     isHxpPath
 *   m IN OUT|!   mimeTypeExtension: the extension, or "!" for none
 *   t IN OUT     translateHxpFile: the expression a page is made into
 *
 * with each text in hex ("-" for the empty one). The texts are every byte
 * alone and between others, '%' with every pair of bytes after it and at
 * every place in a short text, long runs of the bytes each function treats
 * specially, paths of "..", "." and empty segments in every order, names in
 * every case of ".hxp", every page of up to four of the bytes the translator
 * of a page tells apart, and texts drawn at random from the bytes a function
 * tells apart.
 *
 * 'difftest --wwwtext' has the model's functions read the same texts and
 * compares.
 */
#include <hobbes/hobbes.H>
#include "../../bin/hi/www.H"
#include "test.H"

#include <cstdlib>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

std::string hexOf(const std::string& s) {
  if (s.empty()) {
    return "-";
  }
  static const char d[] = "0123456789abcdef";
  std::string r;
  for (const char c : s) {
    const auto b = static_cast<unsigned char>(c);
    r.push_back(d[b >> 4]);
    r.push_back(d[b & 15]);
  }
  return r;
}

struct Writer {
  std::ofstream out;
  size_t        count = 0;
  unsigned int  rnd = 13579;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  // a text of up to n of the pieces given, drawn at random
  std::string draw(const std::vector<std::string>& pieces, unsigned int n) {
    std::string r;
    for (unsigned int k = next() % (n + 1); k > 0; --k) {
      r += pieces[next() % pieces.size()];
    }
    return r;
  }

  void line(char kind, const std::string& in, const std::string& result) {
    this->out << kind << ' ' << hexOf(in) << ' ' << result << '\n';
    ++this->count;
  }

  void decode(const std::string& s) { line('u', s, hexOf(hi::urlDecode(s))); }
  void html(const std::string& s)   { line('h', s, hexOf(hi::htmlEncode(s))); }
  void js(const std::string& s)     { line('j', s, hexOf(makeStdString(hi::jsEscape(makeString(s))))); }

  void document(const std::string& s) {
    const str::pair p = str::lsplit(s, "?");
    line('s', s, hexOf(p.first) + " " + hexOf(p.second));
    HTTPRequest req;
    req.document = s;
    line('g', s, hi::isWebEvalRequest(req) ? "1" : "0");
  }

  void path(const std::string& s) {
    std::string rel;
    line('p', s, hi::wwwRequestPath(s, &rel) ? hexOf(rel) : "!");
    line('x', s, hi::isHxpPath(s) ? "1" : "0");
    std::string ext;
    line('m', s, hi::mimeTypeExtension(s, &ext) ? hexOf(ext) : "!");
  }

  void page(const std::string& s) {
    std::istringstream in(s);
    std::ostringstream out;
    hi::translateHxpFile(in, out);
    line('t', s, hexOf(out.str()));
  }

  void all(const std::string& s) {
    decode(s);
    html(s);
    js(s);
    document(s);
    path(s);
  }
};

}

TEST(LeanWwwText, Written) {
  const char* path = std::getenv("HOBBES_LEAN_WWWTEXT");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Writer w;
  w.out.open(path);
  EXPECT_TRUE(w.out.good());

  // the empty text, and every byte alone, after another and before another
  w.all("");
  for (unsigned int b = 0; b < 256; ++b) {
    const std::string c(1, static_cast<char>(b));
    w.all(c);
    w.decode("%" + c);
    w.decode("%" + c + "4");
    w.decode("%4" + c);
    w.decode("%" + c + c + "z");
    w.html("a" + c + "b");
    w.js("\\" + c);
    w.document("/?" + c);
    w.document("/a" + c + "hxp");
    w.path("/a" + c + "b");
    w.path("a.hx" + c);
    w.path("a" + c + "hxp");
    w.page(c);
    w.page("<" + c);
    w.page("<%" + c + "%>");
  }

  // '%' and '+' at every place in a short text, with digits, letters past
  // 'f' and bytes past 127 after them
  const std::vector<std::string> dec = {"%", "+", "4", "a", "F", "g", "G", " ", "\xff", std::string(1, '\0'), "%%", "%2b", "%25"};
  for (unsigned int n = 0; n <= 5; ++n) {
    for (unsigned int at = 0; at <= n; ++at) {
      std::string s(n, '1');
      s.insert(at, "%");
      w.decode(s);
      s.insert(at, "%");
      w.decode(s);
      s[at] = '+';
      w.decode(s);
    }
  }
  for (unsigned int i = 0; i < 900; ++i) {
    w.decode(w.draw(dec, 9));
  }

  // what htmlEncode and jsEscape replace, among what they do not
  const std::vector<std::string> mark = {"&", "<", ">", "\"", "'", "\\", "\n", "\r", "\t", std::string(1, '\0'), ";", "a", "&amp;", "&lt", "0", "n", "/", "\x80", "\xe2\x80\xa8"};
  for (unsigned int i = 0; i < 500; ++i) {
    const std::string s = w.draw(mark, 10);
    w.html(s);
    w.js(s);
  }

  // documents: with no '?', with one, with several, and paths either side
  const std::vector<std::string> doc = {"/", "?", "/", "a", ".hxp", ".HXP", ".hXp", ".", "..", "x=1", "+", "%2f", "hxp", std::string(1, '\0'), "//", "/./", "/../"};
  for (unsigned int i = 0; i < 900; ++i) {
    const std::string s = w.draw(doc, 8);
    w.document(s);
    w.document("/" + s);
    if (i % 3 == 0) {
      w.decode(s);
    }
  }
  for (const char* d : {"/", "/?", "/?x", "/??", "?", "?/", "//?x", "/./?x", "/index.html", "/report.hxp", "/report.hxp?desk=FX",
                        "/report.hxp/", "/reports//./daily.hxp//?desk=FX", "/reports/archive/../daily.hxp/.", "/report.hxp.txt",
                        "/report.hxp/assets", "/../report.hxp", "/a/../../b.hxp", "report.hxp", ".hxp", "/.hxp", "/x/..hxp"}) {
    w.document(d);
    w.path(d);
  }

  // paths: segments of "..", "." and nothing in every order, hidden names,
  // names with dots at either end and the cases of the page suffix
  const std::vector<std::string> seg = {"/", "/", "..", ".", "a", "b.c", ".h", "...", "a.", ".hxp", ".HxP", "x.hxP", std::string(1, '\0'), "..a", "a..", " "};
  for (unsigned int i = 0; i < 800; ++i) {
    w.path(w.draw(seg, 9));
  }
  const std::vector<std::string> three = {"", ".", "..", "a", "..."};
  for (const auto& a : three) {
    for (const auto& b : three) {
      for (const auto& c : three) {
        w.path(a + "/" + b + "/" + c);
        w.path("/" + a + "/" + b + "/" + c + "/");
        w.document("/" + a + "/" + b + "/" + c + ".hxp/..?q");
      }
    }
  }
  for (const char* sfx : {".hxp", ".HXP", ".Hxp", ".hXp", ".hxP", ".hx", "hxp", ".hxp ", ".hxpp", "\xae" "hxp", ".\x68\x78\xf0", ".h\xd8p", ".\xc8xp"}) {
    w.path(sfx);
    w.path(std::string("/dir/page") + sfx);
    w.document(std::string("/page") + sfx + "?a");
  }

  // pages: every one of up to four of the bytes that begin and end a piece
  // and that are escaped, and longer ones drawn from pieces
  const std::string pageBytes = "<%=>\"\na";
  std::vector<std::string> pagesOf = {""};
  for (unsigned int n = 0; n <= 4; ++n) {
    std::vector<std::string> longer;
    for (const auto& p : pagesOf) {
      w.page(p);
      for (const char c : pageBytes) {
        longer.push_back(p + c);
      }
    }
    pagesOf.swap(longer);
  }
  const std::vector<std::string> piece = {"<", "%", "=", ">", "<%", "%>", "<%=", "\"", "\n", "\\", "a", " x ", "<b>", "y = 1", std::string(1, '\0'), "\xff"};
  for (unsigned int i = 0; i < 1500; ++i) {
    w.page(w.draw(piece, 12));
  }

  // long runs
  for (const char* unit : {"%", "+", "%4", "%41", "&", "<", "\"", "\\", "\n", "/", "../", "./", "a/", "?", "."}) {
    const std::string u(unit);
    std::string s;
    while (s.size() < 6000) {
      s += u;
    }
    w.all(s);
    w.all("/" + s + "x");
    w.path(s + ".hxp");
    w.page(s);
  }

  EXPECT_TRUE(w.out.good());
  EXPECT_TRUE(w.count > 5000);
}
