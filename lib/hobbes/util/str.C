
#include <limits>
#include <hobbes/util/str.H>
#include <cctype>
#include <iterator>
#include <memory>
#include <glob.h>
#include <pwd.h>
#include <unistd.h>
#include <vector>

namespace hobbes { namespace str {

std::string env(const std::string& varname) {
  char* gv = getenv(varname.c_str());
  return gv != nullptr ? std::string(gv) : std::string("");
}

void env(const std::string& varname, const std::string& value) {
  setenv(varname.c_str(), value.c_str(), 1);
}

void repeat(unsigned int n, const std::string& s, seq* out) {
  for (unsigned int i = 0; i < n; ++i) {
    out->push_back(s);
  }
}

seq repeat(unsigned int n, const std::string& s) {
  seq r;
  repeat(n, s, &r);
  return r;
}

unsigned int tableCols(const seqs& tbl) {
  return tbl.size();
}

unsigned int tableRows(const seqs& tbl) {
  return minSize(0, tbl);
}

unsigned int maxStrLen(const seq& col) {
  return maxSize(0, col);
}

lengths maxStrLen(const seqs& tbl) {
  lengths r;
  for (const auto &c : tbl) {
    r.push_back(maxStrLen(c));
  }
  return r;
}

std::string pad(size_t n) {
  return std::string(n, ' ');
}

std::string leftAlign(size_t w, const std::string& x) {
  if (x.size() >= w) {
    return x;
  } else {
    return x + pad(w - x.size());
  }
}

std::string rightAlign(size_t w, const std::string& x) {
  if (x.size() >= w) {
    return x;
  } else {
    return pad(w - x.size()) + x;
  }
}

seq leftAlign(const seq& col) {
  size_t w = maxStrLen(col);
  seq r;
  r.reserve(col.size());
  for (const auto &s : col) {
    r.push_back(leftAlign(w, s));
  }
  return r;
}

seq rightAlign(const seq& col) {
  size_t w = maxStrLen(col);
  seq r;
  r.reserve(col.size());
  for (const auto &s : col) {
    r.push_back(rightAlign(w, s));
  }
  return r;
}

seqs leftAlign(const seqs& tbl) {
  seqs r;
  r.reserve(tbl.size());
  for (auto c = tbl.begin(); c != tbl.end(); ++c) {
    r.push_back(c == tbl.end()-1 ? *c : leftAlign(*c));
  }
  return r;
}

seqs rightAlign(const seqs& tbl) {
  seqs r;
  r.reserve(tbl.size());
  for (const auto &c : tbl) {
    r.push_back(rightAlign(c));
  }
  return r;
}

bool validTable(const seqs& tbl) {
  if (tbl.empty()) {
    return false;
  } else {
    size_t rsz = tbl[0].size();
    for (size_t c = 1; c < tbl.size(); ++c) {
      if (tbl[c].size() < rsz) {
        return false;
      }
    }
    return true;
  }
}

void printAlignedTable(std::ostream& out, const seqs& tbl) {
  if (validTable(tbl)) {
    // draw the header
    for (const auto &c : tbl) {
      out << c[0] << " ";
    }
    out << "\n";

    // draw the divider
    for (auto c = tbl.begin(); c != tbl.end(); ++c) {
      auto N = (c < tbl.end() - 1 ? (*c)[0].size() : maxStrLen(*c));
      out << std::string(N, '-') << " ";
    }
    out << "\n";

    // draw the data
    for (size_t r = 1; r < tbl[0].size(); ++r) {
      for (const auto &c : tbl) {
        out << c[r] << " ";
      }
      out << "\n";
    }
  }
}

void printLeftAlignedTable(std::ostream& out, const seqs& tbl) {
  printAlignedTable(out, leftAlign(tbl));
}

void printRightAlignedTable(std::ostream& out, const seqs& tbl) {
  printAlignedTable(out, rightAlign(tbl));
}

void printHeadlessAlignedTable(std::ostream& out, const seqs& tbl) {
  if (validTable(tbl)) {
    for (size_t r = 0; r < tbl[0].size(); ++r) {
      if (r > 0) out << "\n";
      for (const auto &c : tbl) {
        out << c[r] << " ";
      }
    }
  }
}

void printHeadlessLeftAlignedTable(std::ostream& out, const seqs& tbl) {
  printHeadlessAlignedTable(out, leftAlign(tbl));
}

void printHeadlessRightAlignedTable(std::ostream& out, const seqs& tbl) {
  printHeadlessAlignedTable(out, rightAlign(tbl));
}

std::string showLeftAlignedTable(const seqs& tbl) {
  std::ostringstream ss;
  printAlignedTable(ss, leftAlign(tbl));
  return ss.str();
}

std::string showRightAlignedTable(const seqs& tbl) {
  std::ostringstream ss;
  printAlignedTable(ss, rightAlign(tbl));
  return ss.str();
}

std::string demangle(const char* tn) {
  if (tn == nullptr) {
    return "";
  }

  int   s   = 0;
  char* dmn = abi::__cxa_demangle(tn, nullptr, nullptr, &s);

  if (dmn == nullptr) {
    return std::string(tn);
  } else {
    std::string r(dmn);
    free(dmn);
    return r;
  }
}

std::string demangle(const std::type_info& ti) {
  return demangle(ti.name());
}

pair splitAt(const std::string& s, unsigned int i) {
  if (i >= s.size()) {
    return pair(s, "");
  } else {
    return pair(s.substr(0, i), s.substr(i, s.size()));
  }
}

pair lsplit(const std::string& s, const std::string& ss) {
  size_t p = s.find(ss);
  if (p == std::string::npos) {
    return pair(s, "");
  } else {
    return pair(s.substr(0, p), s.substr(p + ss.size(), s.size()));
  }
}

pair rsplit(const std::string& s, const std::string& ss) {
  size_t p = s.rfind(ss);
  if (p == std::string::npos) {
    return pair("", s);
  } else {
    return pair(s.substr(0, p), s.substr(p + ss.size(), s.size()));
  }
}

seq csplit(const std::string& str, const std::string& pivot) {
  using size_type = std::string::size_type;

  if (pivot.empty()) {
    return seq(1, str); // (it would be found at the same place for ever)
  }

  seq       ret;
  size_type mp = 0;

  while (mp != std::string::npos) {
    size_type nmp = str.find(pivot, mp);

    if (nmp == std::string::npos) {
      ret.push_back(str.substr(mp, str.size() - mp));
      mp = nmp;
    } else {
      ret.push_back(str.substr(mp, nmp - mp));
      mp = nmp + pivot.size();
    }
  }

  return ret;
}

pair readWhile(bool (*P)(char), const std::string& s) {
  return splitAt(s, firstFailIndex(P, s));
}

bool isNyb(char c) {
  return (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') || (c >= '0' && c <= '9');
}

char denyb(char c) {
  if (c >= 'a' && c <= 'f') {
    return 10 + (c - 'a');
  } else if (c >= 'A' && c <= 'F') {
    return 10 + (c - 'A');
  } else if (c >= '0' && c <= '9') {
    return (c - '0');
  } else {
    return 0;
  }
}

unsigned char dehex(const std::string& x) {
  if (x.size() == 4 && x[0] == '0' && (x[1] == 'x' || x[1] == 'X')) {
    return (denyb(x[2]) << 4) | denyb(x[3]);
  } else if (x.size() == 2) {
    return (denyb(x[0]) << 4) | denyb(x[1]);
  } else {
    return 0;
  }
}

std::vector<unsigned char> dehexs(const std::string& x) {
  std::vector<unsigned char> r;
  unsigned int i = (x.size() > 2 && x[0] == '0' && (x[1] == 'X' || x[1] == 'x')) ? 2 : 0;
  while (i < x.size()) {
    r.push_back((denyb(x[i]) << 4) | denyb(x[i+1]));
    i += 2;
  }
  return r;
}

char nyb(unsigned char x) {
  static const char cs[] = "0123456789abcdef";
  return cs[x % 16];
}

std::string hex(unsigned char x) {
  const char d[] = {nyb(x >> 4), nyb(x & 0x0F), '\0'};
  return std::string(d);
}

std::string hex(const std::vector<unsigned char>& cs) {
  std::ostringstream ss;
  ss << "0x";
  for (const unsigned char c : cs) {
    ss << hex(c);
  }
  return ss.str();
}

std::string hex(const unsigned char* b, size_t sz) {
  const unsigned char* e = b + sz;

  std::ostringstream ss;
  ss << "0x";
  for (const unsigned char* c = b; c != e; ++c) {
    ss << hex(*c);
  }
  return ss.str();
}


std::string escape(const std::string& cs) {
  std::ostringstream result;
  for (auto c : cs) {
    switch (c) {
    case '"':
      result << "\\\"";
      break;
    case '\'':
      result << "\\'";
      break;
    case '\n':
      result << "\\n";
      break;
    case '\t':
      result << "\\t";
      break;
    case '\r':
      result << "\\r";
      break;
    case '\\':
      result << "\\\\";
      break;
    case '\0':
      result << "\\0";
      break;
    default:
      result.put(c);
      break;
    }
  }
  return result.str();
}

std::string unescape(const std::string& cs) {
  std::ostringstream result;
  bool esc = false;
  for (auto c = cs.begin(); c != cs.end(); ++c) {
    if (*c == '\\' && !esc) {
      esc = true;
    } else if (esc) {
      switch (*c) {
      case 'n':
        result << "\n";
        break;
      case 't':
        result << "\t";
        break;
      case 'r':
        result << "\r";
        break;
      case '0':
        result.put('\0');
        break;
      case 'x': {
          // only step onto a digit that exists: incrementing an iterator that
          // is already at the end is undefined, and leaves the following
          // 'c != cs.end()' guard passing on a past-the-end iterator, so a
          // string ending in "\x" read one byte beyond the buffer
          char b1 = 0; char b2 = 0;
          if (std::next(c) != cs.end()) { ++c; b1 = *c; }
          if (std::next(c) != cs.end()) { ++c; b2 = *c; }
          result.put((denyb(b1) << 4) + denyb(b2));
          break;
        }
      default:
        result.put(*c);
      }
      esc = false;
    } else {
      result.put(*c);
    }
  }
  return result.str();
}

bool endsWith(const std::string& s, const std::string& sfx) {
  return s.size() >= sfx.size() && s.substr(s.size() - sfx.size(), s.size()) == sfx;
}

std::string show(const set& ss) {
  if (ss.empty()) {
    return "{}";
  } else {
    std::ostringstream r;
    r << "{";
    auto s = ss.begin();
    r << *s;
    ++s;
    while (s != ss.end()) {
      r << ", ";
      r << *s;
      ++s;
    }
    r << "}";
    return r.str();
  }
}

std::string show(const named_strings& cfg) {
  if (cfg.empty()) {
    return "{}";
  } else {
    std::ostringstream r;
    r << "{";
    auto f = cfg.begin();
    r << f->first << "=" << f->second;
    ++f;
    while (f != cfg.end()) {
      r << ", ";
      r << f->first << "=" << f->second;
      ++f;
    }
    r << "}";
    return r.str();
  }
}

char readCharDef(const std::string& x) {
  if (x.empty()) {
    return 0;
  } else if (x[0] != '\'') {
    return x[0]; // ?
  } else {
    // the text between the quotes is read as the text of a string literal
    // is, so that '\x41' is the same char as "\x41"[0]
    std::string body = x.substr(1);
    if (body.size() >= 2 && body.back() == '\'') {
      body.pop_back();
    }
    const std::string cs = unescape(body);
    if (!cs.empty()) {
      return cs[0];
    }
    return x.size() > 2 ? x[2] : 0;
  }
}

bool charIn(char c, const char* ps) {
  while (*ps != '\0') {
    if (c == *ps) {
      return true;
    }
    ++ps;
  }
  return false;
}

bool isDigit(char c) {
  return std::isdigit(c) != 0;
}

bool isNotDigit(char c) {
  return !isDigit(c);
}

unsigned int firstFailIndex(bool (*P)(char), const std::string& s) {
  unsigned int i = 0;
  while (i < s.size()) {
    if (!P(s[i])) {
      break;
    }
    ++i;
  }
  return i;
}

std::string cdelim(const seq& ss, const std::string& d) {
  if (ss.empty()) {
    return "";
  } else {
    std::ostringstream r;
    r << ss[0];
    for (unsigned int s = 1; s < ss.size(); ++s) {
      r << d << ss[s];
    }
    return r.str();
  }
}

// read and expand environment variable references in strings and paths
std::string epAppend(const std::string& lhs, const std::string& rhs) { return lhs + rhs; }
std::string epLookup(const std::string& lhs, const std::string& var) { return lhs + env(var); }

std::string expandVars(const std::string& x) {
  return
    foldWithFormat(
      x,
      std::string(),
      &epAppend,
      &epLookup
    );
}

bool relativePathInRoot(const std::string& path, std::string* relPath) {
  if (path.empty()) {
    return false;
  }

  seq out;
  for (const auto& seg : csplit(path, "/")) {
    if (seg.empty() || seg == ".") {
      continue;
    } else if (seg == "..") {
      if (out.empty()) {
        return false;
      }
      out.pop_back();
    } else {
      out.push_back(seg);
    }
  }

  *relPath = cdelim(out, "/");
  return true;
}

// the home directory for a '~' or '~user' prefix, or false if there is none
static bool homeDir(const std::string& user, std::string* out) {
  if (user.empty()) {
    *out = env("HOME");
    if (!out->empty()) {
      return true;
    }
  }

  long bsz = sysconf(_SC_GETPW_R_SIZE_MAX);
  std::vector<char> buf(bsz > 0 ? static_cast<size_t>(bsz) : 16384);
  struct passwd pw {};
  struct passwd* r = nullptr;
  int rc = user.empty() ? getpwuid_r(getuid(), &pw, buf.data(), buf.size(), &r)
                        : getpwnam_r(user.c_str(), &pw, buf.data(), buf.size(), &r);
  if (rc != 0 || r == nullptr || r->pw_dir == nullptr) {
    return false;
  }
  *out = r->pw_dir;
  return true;
}

static bool isVarStart(char c) { return std::isalpha(static_cast<unsigned char>(c)) != 0 || c == '_'; }
static bool isVarChar(char c)  { return std::isalnum(static_cast<unsigned char>(c)) != 0 || c == '_'; }

std::string expandPath(const std::string& x) {
  // x reaches here from untrusted type-checker input (LoadFile constraints,
  // lib/hobbes/db/bindings.C) as well as trusted local paths. This used to be
  // wordexp(), which is a shell in all but name: WRDE_NOCMD stopped it running
  // $(...)/`...` command substitutions (STRFR-433916), but nothing stops it
  // expanding a pathname pattern, and glibc's glob() recurses once per
  // directory level of a pattern -- a path with a '*' and some thousands of
  // '/'s overflowed the stack while type checking (OSS-Fuzz 566427894).
  // Arithmetic $((...)) and nested ${...} are recursive descents of the same
  // kind. None of that was ever wanted here: only the first word of the
  // expansion was kept, so a pattern matching several files quietly opened
  // one of them. So expand exactly what this is documented to expand, in one
  // pass: a leading '~' or '~user', and $NAME / ${NAME} environment
  // variables. Anything else, including a '$' not followed by a variable name,
  // is copied through as written.
  std::string r;
  size_t i = 0;

  if (!x.empty() && x[0] == '~') {
    size_t e = x.find('/');
    if (e == std::string::npos) {
      e = x.size();
    }
    std::string home;
    if (homeDir(x.substr(1, e - 1), &home)) {
      r = home;
      i = e;
    }
  }

  while (i < x.size()) {
    char c = x[i];
    if (c == '$' && i + 1 < x.size() && isVarStart(x[i + 1])) {
      size_t e = i + 2;
      while (e < x.size() && isVarChar(x[e])) {
        ++e;
      }
      r += env(x.substr(i + 1, e - i - 1));
      i = e;
    } else if (c == '$' && i + 2 < x.size() && x[i + 1] == '{' && isVarStart(x[i + 2])) {
      size_t e = i + 3;
      while (e < x.size() && isVarChar(x[e])) {
        ++e;
      }
      if (e < x.size() && x[e] == '}') {
        r += env(x.substr(i + 2, e - i - 2));
        i = e + 1;
      } else {
        r += c;
        ++i;
      }
    } else {
      r += c;
      ++i;
    }
  }
  return r;
}

// display a byte count in typical units
std::string showDataSize(size_t bytes) {
  size_t kilos = 1024;
  size_t megas = kilos * kilos;
  size_t gigas = kilos * megas;
  size_t teras = kilos * gigas;

  if ((bytes / teras) > 0) {
    return from(static_cast<double>(bytes) / static_cast<double>(teras)) + "TB";
  } else if ((bytes / gigas) > 0) {
    return from(static_cast<double>(bytes) / static_cast<double>(gigas)) + "GB";
  } else if ((bytes / megas) > 0) {
    return from(static_cast<double>(bytes) / static_cast<double>(megas)) + "MB";
  } else if ((bytes / kilos) > 0) {
    return from(static_cast<double>(bytes) / static_cast<double>(kilos)) + "KB";
  } else {
    return from(bytes) + "B";
  }
}

/******
 * represent a set of strings as a tree of common prefixes
 ******/
class ptnode {
public:
  ptnode() : terminal(false) {
  }

  void insert(const std::string& x) {
    ptnode* n = this;
    for (char c : x) {
      auto child = n->children.find(c);
      if (child != n->children.end()) {
        n = child->second.get();
      } else {
        auto* nc = new ptnode();
        n->children[c] = std::unique_ptr<ptnode>(nc);
        n = nc;
      }
    }
    n->terminal = true;
  }

  std::map<size_t, seq> rankedMatches(const std::string& x, size_t maxDist) const {
    std::map<size_t, seq> r;
    std::set<const ptnode*> inserted;
    findRankedMatches("", x, 0, 0, maxDist, &r, &inserted);
    return r;
  }

  seq closestMatches(const std::string& x, size_t maxDist) const {
    std::map<size_t, seq> rms = rankedMatches(x, maxDist);

    seq r;
    for (const auto& rm : rms) {
      r.insert(r.end(), rm.second.begin(), rm.second.end());
    }
    return r;
  }
private:
  using Children = std::map<char, std::unique_ptr<ptnode>>;
  Children children;

  // does this node complete a valid word?
  bool terminal;

  // search for sub-words within the maximum edit distance of an input string
  void findRankedMatches(const std::string& pfx, const std::string& x, size_t xi, size_t edits, size_t maxDist, std::map<size_t, seq>* r, std::set<const ptnode*>* inserted) const {
    if (edits >= maxDist) return;

    // if we've reached a complete string, perhaps add it to the result set
    if (this->terminal) {
      size_t tedits = edits + (x.size() - xi);
      if (tedits < maxDist) {
        if (inserted->find(this) == inserted->end()) {
          (*r)[tedits].push_back(pfx);
          inserted->insert(this);
        }
      }
    }

    // try to modify input chars or insert valid child chars
    for (const auto& child : this->children) {
      std::string   pfxC = pfx + std::string(1, child.first);
      const ptnode* c    = child.second.get();

      if (xi < x.size()) {
        if (x[xi] == child.first) {
          // matched, no edit necessary
          c->findRankedMatches(
            pfxC,
            x,
            xi+1,
            edits,
            maxDist,
            r,
            inserted
          );
        } else {
          // change the current char
          c->findRankedMatches(
            pfxC,
            x,
            xi+1,
            edits + 1,
            maxDist,
            r,
            inserted
          );
        }
      }

      // insert a character
      c->findRankedMatches(
        pfxC,
        x,
        xi,
        edits + 1,
        maxDist,
        r,
        inserted
      );
    }

    // also try to delete an input char
    findRankedMatches(pfx, x, xi+1, edits+1, maxDist, r, inserted);
  }
};

prefix_tree::prefix_tree(const seq& xs) : root(new ptnode()) {
  for (const auto& x : xs) {
    this->root->insert(x);
  }
}

prefix_tree::prefix_tree(const set& xs) : root(new ptnode()) {
  for (const auto& x : xs) {
    this->root->insert(x);
  }
}

prefix_tree::~prefix_tree() {
  delete this->root;
}

std::map<size_t, seq> prefix_tree::rankedMatches(const std::string& x, size_t maxDist) const {
  return this->root->rankedMatches(x, maxDist);
}

seq prefix_tree::closestMatches(const std::string& x, size_t maxDist) const {
  return this->root->closestMatches(x, maxDist);
}

// how far is one string from another string?
size_t editDistance(const std::string& x, const std::string& y) {
  std::map<size_t, seq> r = prefix_tree(strings(y)).rankedMatches(x, std::max<size_t>(x.size(), y.size()));

  if (!r.empty()) {
    return r.begin()->first;
  } else {
    return std::max<size_t>(x.size(), y.size()); // seems unlikely ...
  }
}

// find the strings out of a set that are at most the given edit distance away from an input string
// (note: this is just a quick and dirty method ... todo: use the obvious prefix tree search)
seq closestMatches(const std::string& x, const set& ss, size_t maxDist) {
  return prefix_tree(ss).closestMatches(x, maxDist);
}

seq closestMatches(const std::string& x, const seq& ss, size_t maxDist) {
  return prefix_tree(ss).closestMatches(x, maxDist);
}

// ensure that a string has a given suffix (add it if it's not there)
std::string mustEndWith(const std::string& x, const std::string& sfx) {
  if (x.substr(x.size() - sfx.size()) == sfx) {
    return x;
  } else {
    return x + sfx;
  }
}

bool parseNonNegative(const std::string& s, size_t max, size_t* out) {
  if (s.empty()) {
    return false;
  }
  size_t v = 0;
  for (const char c : s) {
    if (c < '0' || c > '9') {
      return false;
    }
    const size_t d = static_cast<size_t>(c - '0');
    if (v > (std::numeric_limits<size_t>::max() - d) / 10) {
      return false;
    }
    v = v * 10 + d;
    if (v > max) {
      return false;
    }
  }
  *out = v;
  return true;
}

// is x a plain identifier? (declaration in str.H documents why)
bool isIdentifier(const std::string& x) {
  if (x.empty()) {
    return false;
  }
  const auto alpha = [](unsigned char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
  };
  const auto alnum = [&](unsigned char c) { return alpha(c) || (c >= '0' && c <= '9'); };
  if (!alpha(static_cast<unsigned char>(x[0]))) {
    return false;
  }
  for (const char c : x) {
    if (!alnum(static_cast<unsigned char>(c))) {
      return false;
    }
  }
  return true;
}

// get a set of filesystem objects matching a pattern
str::seq paths(const std::string& p) {
  glob_t g;
  if (glob(p.c_str(), 0, nullptr, &g) != 0) {
    return str::seq();
  } else if (g.gl_pathc == 0) {
    globfree(&g);
    return str::seq();
  } else {
    str::seq r;
    for (size_t i = 0; i < g.gl_pathc; ++i) {
      r.push_back(g.gl_pathv[i]);
    }
    globfree(&g);
    return r;
  }
}

}}

