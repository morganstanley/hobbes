
#include <hobbes/hobbes.H>
#include <hobbes/db/file.H>
#include <hobbes/fregion.H>
#include <hobbes/slmap.H>
#include <fstream>
#include "test.H"

#include <cerrno>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#define DEF_STR(x) SDEF_STR(x)
#define SDEF_STR(x) #x

using namespace hobbes;
using namespace hobbes::fregion;

class PythonProc {
public:
  PythonProc(const std::string& py, const std::string& moddir, const std::string& script, const std::string& db) : py(py), moddir(moddir), script(script), db(db)
  {
    if(this->py.empty()) {
      this->argv.push_back("/usr/bin/env");
      this->argv.push_back("python3");
    } else {
      this->argv.push_back(this->py.c_str());
    }
    this->argv.push_back(this->script.c_str());
    this->argv.push_back(this->db.c_str());
    this->argv.push_back(nullptr); // end
  }

  int run() {
    pid_t pid = fork();
    if (pid == -1) {
      throw std::runtime_error("error while fork: " + std::string(strerror(errno)));
    } else if (pid == 0) {
      setenv("PYTHONPATH", this->moddir.c_str(), 1);
      execv(this->argv[0], const_cast<char* const*>(this->argv.data()));

      std::cout << "error trying to exec '" << argv[0] << "' : " << strerror(errno) << std::endl;
      exit(-1);
    } else {
      // Reap this child specifically. wait() takes whichever child exits
      // first, and this process has others: the Spawn group runs mock-proc and
      // the PREPL group spawns machine REPLs, so a straggler from either can
      // be reaped here and its status reported as python's. That is a silent
      // wrong answer in both directions -- a failing script read as a pass, or
      // a passing one as a failure with an exit code the script never returns.
      // ipc/prepl.C reaps its own child for the same reason.
      int ws = 0;
      while (waitpid(pid, &ws, 0) == -1) {
        if (errno != EINTR) {
          throw std::runtime_error("error waiting for python: " + std::string(strerror(errno)));
        }
      }

      // a script killed by a signal has no exit status to report; say so
      // rather than returning WEXITSTATUS of a status that never held one
      if (!WIFEXITED(ws)) {
        throw std::runtime_error("python did not exit normally (status " + std::to_string(ws) + ")");
      }
      return WEXITSTATUS(ws);
    }
  }
private:
  std::string py;
  std::string moddir;
  std::string script;
  std::string db;
  std::vector<const char*> argv;
};

#if defined(PYTHON_EXECUTABLE) and defined(SCRIPT_DIR)
static std::string mkFName(const std::string& ext = "db") {
  return hobbes::uniqueFilename("/tmp/hdb-unittest", "." + ext);
}
#endif

using IArr = std::array<int, 10>;
DEFINE_STRUCT(
  TestStruct,
  (int, x),
  (double, y),
  (IArr, xs)
);

DEFINE_VARIANT(
  TestPyVariant,
  (cars, int),
  (dogs, double),
  (chickens, IArr)
);

DEFINE_TYPE_ALIAS(Chickens, int);

template <typename T, size_t N>
  struct CustomBuffer {
    T buffer[N];
  };

namespace hobbes { namespace fregion {
template <typename T, size_t N>
  struct store<CustomBuffer<T,N>> {
    static const bool  can_memcpy = store<std::array<T,N>>::can_memcpy;

    static ty::desc    storeType()                                    { return ty::app(ty::prim("CustomBuffer", ty::fn("t","n", ty::array(ty::var("t"), ty::var("n")))), store<T>::storeType(), ty::nat(N)); }
    static size_t      size()                                         { return store<std::array<T,N>>::size(); }
    static size_t      alignment()                                    { return store<std::array<T,N>>::alignment(); }
    static void        write(imagefile* f, void* p,       const T& x) { store<std::array<T,N>>::write(f, p, reinterpret_cast<const std::array<T,N>&>(x)); }
    static void        read (imagefile* f, const void* p, T* x)       { store<std::array<T,N>>::read(f, p, reinterpret_cast<std::array<T,N>*>(x)); }
  };
}}

void makeTestData(const std::string& path) {
  hobbes::fregion::writer w(path);
  *w.define<bool>   ("f") = true;
  *w.define<char>   ("c") = 'e';
  *w.define<uint8_t>("b") = 0xff;
  *w.define<short>  ("s") = 42;
  *w.define<int>    ("i") = 42;
  *w.define<int16_t>("ns") = -42;
  *w.define<int32_t>("ni") = -42;
  *w.define<int64_t>("nl") = -42;
  *w.define<float>  ("e") = 3.14159;
  *w.define<double> ("d") = 3.14159;

  *w.define<std::pair<int, double>>("p") = std::make_pair(42, 3.14159);

  auto& xs = *w.define<std::array<int, 10>>("xs");
  for (size_t i = 0; i < xs.size(); ++i) {
    xs[i] = i;
  }

  auto& mat = *w.define<std::array<std::array<int,10>,10>>("mat");
  for (size_t i = 0; i < mat.size(); ++i) {
    for (size_t j = 0; j < mat[i].size(); ++j) {
      mat[i][j] = i*j;
    }
  }

  auto& ts = *w.define<TestStruct>("ts");
  ts.x = 42;
  ts.y = 3.14159;
  for (size_t i = 0; i < ts.xs.size(); ++i) {
    ts.xs[i] = i;
  }

  auto& tss = *w.define<std::array<TestStruct, 10>>("tss");
  for (size_t i = 0; i < tss.size(); ++i) {
    tss[i].x = 42*i;
    tss[i].y = 3.14159*i;
    for (size_t j = 0; j < tss[i].xs.size(); ++j) {
      tss[i].xs[j] = j*i;
    }
  }

  *w.define<TestPyVariant>("tv") = TestPyVariant::cars(42);

  auto& tvs = *w.define<std::array<TestPyVariant, 10>>("tvs");
  for (size_t i = 0; i < 10; ++i) {
    switch (i%3) {
    case 0:
      tvs[i] = TestPyVariant::cars(i);
      break;
    case 1:
      tvs[i] = TestPyVariant::dogs(i*3.14159);
      break;
    case 2:
    default: {
      IArr cs;
      for (size_t i = 0; i < cs.size(); ++i) { cs[i] = i; }
      tvs[i] = TestPyVariant::chickens(cs);
      break;
    }}
  }

  std::vector<TestStruct> vtss;
  for (size_t i = 0; i < 100; ++i) {
    TestStruct ts;
    ts.x = 42*i;
    ts.y = 3.14159*i;
    for (size_t j = 0; j < ts.xs.size(); ++j) {
      ts.xs[j] = i*j;
    }
    vtss.push_back(ts);
  }
  w.define("vtss", vtss);

  auto& s = w.series<TestStruct>("stss",10);
  for (size_t i = 0; i < 100; ++i) {
    TestStruct ts;
    ts.x = 42*i;
    ts.y = 3.14159*i;
    for (size_t j = 0; j < ts.xs.size(); ++j) {
      ts.xs[j] = i*j;
    }
    s(ts);
  }

  w.define<hobbes::variant<hobbes::unit, std::string>>("ms_none", hobbes::variant<hobbes::unit, std::string>(hobbes::unit()));
  w.define<hobbes::variant<hobbes::unit, std::string>>("ms_just", hobbes::variant<hobbes::unit, std::string>(std::string("chicken")));

  w.define<Chickens>("chickens")->value = 42;
  strcpy(w.define<CustomBuffer<char, 10>>("cbuffer")->buffer, "chickens");

  hobbes::slmap<int, int> m("slmap", w);
  m.insert(42, 31337);
  m.insert(99, 100);
  m.insert(0, 7); // equal to the root's (zero-filled) key

  hobbes::slmap<int, int> m5("slmap5", w);
  m5.insert(5, 50);
  m5.insert(-3, 8);

  // a sequence of values with a type application in their type (here the
  // strings, stored as file references), as every hog log has: fregion.py
  // looks for the free variables of such a type when it substitutes it for the
  // sequence's element type
  auto& sps = w.series<std::pair<int, std::string>>("sps", 10);
  for (int i = 0; i < 25; ++i) {
    sps(std::make_pair(i, "chicken" + std::to_string(i)));
  }
}

void makeTestScript(const std::string& path) {
  const char* script = R"SCRIPT(
import fregion
import sys

class RepReader:
  def __init__(self,renv,ty):
    self.r = fregion.makeReader(renv,ty)
  def read(self,m,o):
    return self.r.read(m,o)

fregion.FRegion.addType("Chickens", lambda renv, ty, repty: RepReader(renv,repty))
fregion.FRegion.addType("CustomBuffer", lambda renv, ty, repty: RepReader(renv,repty))

f = fregion.FRegion(sys.argv[1])
if (f.s != 42):
  print("Expected f.s=42 but f.s="+str(f.s))
  sys.exit(-1)
if (f.ts.x != 42):
  print("Expected f.ts.x=42 but f.ts.x="+str(f.ts.x))
  sys.exit(-1)
if (f.p[0] != 42):
  print("Expected f.p[0]=42 but f.p[0]="+str(f.p[0]))
  sys.exit(-1)
if (f.tv.cn != 'cars' or f.tv.value != 42):
  print("Expected f.tv=|cars=42| but f.tv="+str(f.tv))
  sys.exit(-1)
if (sum([sum(xs) for xs in f.mat]) != 2025):
  print("Expected matrix to sum to 2025 but failed: "+str(f.mat))
  sys.exit(-1)
if (sum(map(lambda ts:ts.x,f.tss)) != 1890):
  print("Expected .x over f.tss to sum to 1890 but failed: "+str(f.tss))
  sys.exit(-1)
if (sum([sum(x.value) for x in f.tvs if x.cn=='chickens']) != 135):
  print("Expected chickens matched out of f.tvs to sum to 135 but failed: "+str(f.tvs))
  sys.exit(-1)

if (sum(map(lambda v:v.x, f.stss)) != 207900):
  print("Expected .x over f.stss to sum to 207900 but failed: "+str(f.stss))
  sys.exit(-1)

if (f.ms_none != None):
  print("Expected 'maybe' type with nothing as python None value: " + str(f.ms_none))
  sys.exit(-1)
if (f.ms_just != "chicken"):
  print("Expected 'maybe' type with something as just that value: " + str(f.ms_just))
  sys.exit(-1)

if (f.chickens != 42):
  print("Expected custom 'Chickens' type to read as 42: " + str(f.chickens))
  sys.exit(-1)

def explode(s):
  r=[]
  for i in range(len(s)):
    r.append(s[i])
  return r

expectCB='chickens'
if (b''.join(f.cbuffer[0:len(expectCB)]).decode('utf-8') != expectCB):
  from pprint import pprint
  pprint(f.cbuffer[0:len(expectCB)])
  pprint(expectCB)
  print("Expected 'cbuffer' to equal 'chickens': " + str(f.cbuffer))
  sys.exit(-1)

if (f.slmap[42] != 31337):
  print("Expected slmap to have a key=42 mapping: " + str(f.slmap))
  sys.exit(-1)

if (f.slmap[0] != 7 or not(0 in f.slmap) or f.slmap[1] != None or (1 in f.slmap)):
  print("Expected slmap to map 0 to 7, and not to map 1")
  sys.exit(-1)

if (len(f.slmap) != 3 or list(f.slmap) != [(0, 7), (42, 31337), (99, 100)]):
  print("Expected slmap to hold 3 entries in key order: " + str(list(f.slmap)))
  sys.exit(-1)

if (f.slmap5[0] != None or (0 in f.slmap5) or f.slmap5[5] != 50):
  print("Expected slmap5 to map 5 to 50, and not to map 0 (the root's key)")
  sys.exit(-1)

if (f.ns != -42 or f.ni != -42 or f.nl != -42):
  print("Expected signed short, int and long to read as -42: " + str((f.ns, f.ni, f.nl)))
  sys.exit(-1)

if (f.slmap5[-3] != 8 or not(-3 in f.slmap5) or list(f.slmap5) != [(-3, 8), (5, 50)]):
  print("Expected slmap5 to map -3 to 8, ahead of 5: " + str(list(f.slmap5)))
  sys.exit(-1)

if ([(v[0], v[1]) for v in f.sps] != [(i, "chicken" + str(i)) for i in range(25)]):
  print("Expected sps to hold 25 pairs of a number and its name: " + str([(v[0], v[1]) for v in f.sps]))
  sys.exit(-1)

if (fregion.typeStepsLeft() != None):
  print("Expected no type steps to be counted once the file is open: " + str(fregion.typeStepsLeft()))
  sys.exit(-1)

sys.exit(0)
  )SCRIPT";

  std::ofstream f(path.c_str());
  f << script;
}

TEST(Python, FRegion) {
#if !defined(PYTHON_EXECUTABLE) or !defined(SCRIPT_DIR)
  std::cout << "Warning: no python compatibility tests will be run" << std::endl;
#else
  auto db = mkFName("db");
  auto py = mkFName("py");
  try {
    makeTestData(db);
    makeTestScript(py);

    std::cout << "Using Python executable: " << DEF_STR(PYTHON_EXECUTABLE) << std::endl;
    PythonProc p(DEF_STR(PYTHON_EXECUTABLE), DEF_STR(SCRIPT_DIR), py, db);
    EXPECT_EQ(p.run(), 0);

    unlink(py.c_str());
    unlink(db.c_str());
  } catch (...) {
    unlink(py.c_str());
    unlink(db.c_str());
    throw;
  }
#endif
}

// The page-entry chain fregion.py follows comes straight out of the file, so a
// corrupt or untrusted image can point a link out of range or back at a block
// already read. This script crafts such files and confirms the reader raises a
// clear error rather than recursing until the interpreter dies (STRFR-433962).
// It writes its crafted bytes to the path it is given as argv[1] and exits 0
// only if every case is rejected cleanly (never RecursionError, never silent).
void makeCorruptPageScript(const std::string& path) {
  static const char script[] = R"SCRIPT(
import sys, struct
import fregion

scratch = sys.argv[1]
PS = 64

def hdr(pagesize=PS, version=1):
    return struct.pack('I', 0x10A1DB0D) + struct.pack('H', pagesize) + struct.pack('H', version)

def expect_rejected(name, data):
    with open(scratch, 'wb') as fh:
        fh.write(data)
    try:
        fregion.FREnvelope(scratch)
    except RecursionError:
        print('FAIL', name, '-> RecursionError'); sys.exit(1)
    except Exception as ex:
        print('ok', name, '->', ex); return
    print('FAIL', name, '-> no exception raised'); sys.exit(1)

# a cyclic page chain: block0 -> page2 -> page3 -> page2 ...
d = bytearray(hdr() + bytes(4 * PS - 8))
struct.pack_into('H', d, 8, 0)          # block0: no entries
struct.pack_into('Q', d, PS - 8, 2)     # block0 link -> page 2
struct.pack_into('H', d, 2 * PS, 0)
struct.pack_into('Q', d, 3 * PS - 8, 3) # page2 link -> page 3
struct.pack_into('H', d, 3 * PS, 0)
struct.pack_into('Q', d, 4 * PS - 8, 2) # page3 link -> page 2 (cycle)
expect_rejected('cyclic page link', bytes(d))

# a link pointing far past the end of the file
d = bytearray(hdr() + bytes(PS - 8))
struct.pack_into('H', d, 8, 0)
struct.pack_into('Q', d, PS - 8, 1000)  # -> offset 64000 in a 64 byte file
expect_rejected('out-of-range page link', bytes(d))

# a block with every entry in use has to link to a later page, never to page 0
d = bytearray(hdr() + bytes(PS - 8))
for k in range(8, PS - 8, 2):
    struct.pack_into('H', d, k, 1)
struct.pack_into('Q', d, PS - 8, 0)
expect_rejected('full block linking to page 0', bytes(d))

# a page size that does not even fit in the file
d = bytearray(hdr() + bytes(32))        # 40 bytes, but the header claims 64
expect_rejected('truncated page block', bytes(d))

# a page size too small to hold the header and a page-table link
expect_rejected('undersized page size', hdr(4) + bytes(16))

print('all corrupt page chains rejected cleanly')
sys.exit(0)
)SCRIPT";

  std::ofstream f(path.c_str());
  f << script;
}

TEST(Python, FRegionRejectsCorruptPageChains) {
#if !defined(PYTHON_EXECUTABLE) or !defined(SCRIPT_DIR)
  std::cout << "Warning: no python compatibility tests will be run" << std::endl;
#else
  auto scratch = mkFName("db");
  auto py = mkFName("py");
  try {
    makeCorruptPageScript(py);

    PythonProc p(DEF_STR(PYTHON_EXECUTABLE), DEF_STR(SCRIPT_DIR), py, scratch);
    EXPECT_EQ(p.run(), 0);

    unlink(py.c_str());
    unlink(scratch.c_str());
  } catch (...) {
    unlink(py.c_str());
    unlink(scratch.c_str());
    throw;
  }
#endif
}


// fregion.py works out a layout and makes a reader for every variable as it
// opens a file, by evaluating type descriptions that the file supplies. A type
// function that uses its parameter twice doubles that work at each level of
// application, and printing such a type into an error message doubles the text,
// so a description of a few KB could keep FRegion() busy for good. It counts
// its steps now and refuses a file that asks for too many.
//
// These files hold one small description each (none is evaluated here: the
// descriptions are only encoded and stored).
#if defined(PYTHON_EXECUTABLE) and defined(SCRIPT_DIR)
static const size_t typeBudgetDepth = 40;

// define a variable of any type, as 'sz' bytes that start with 'x'
static void defineTyped(imagefile* f, const std::string& vn, const ty::desc& t, int64_t x = 42, size_t sz = sizeof(int64_t)) {
  size_t dloc = findSpace(f, pagetype::data, sz, alignof(int64_t));
  addBinding(f, vn, ty::encoding(t), dloc);
  auto* p = reinterpret_cast<uint8_t*>(mapFileData(f, dloc, sz));
  memset(p, 0, sz);
  memcpy(p, &x, sizeof(x));
  unmapFileData(f, p, sz);
}

// \t.{f0:t, f1:t}
static ty::desc twiceFn() {
  return ty::fn("t", ty::rec("f0", 0, ty::var("t"), "f1", 8, ty::var("t")));
}

// pn (pn (... (pn long))), 'depth' applications of a primitive that stands for 'fn'
static ty::desc appChain(const std::string& pn, const ty::desc& fn, size_t depth) {
  ty::desc t = ty::prim("long");
  for (size_t i = 0; i < depth; ++i) {
    t = ty::app(ty::prim(pn, fn), t);
  }
  return t;
}

// datetime<\t.datetime<\t. ... end ...>({f0:t,f1:t})>({f0:t,f1:t}) long
//
// Each function hands a record of two of its argument to the next one, so the
// argument that reaches 'end' has 2^depth leaves though nothing has walked it:
// it is one object used twice, in a record used twice, and so on. If 'end'
// can't be applied to it, fregion.py prints it.
static ty::desc sharedArgChain(const ty::desc& end, size_t depth) {
  ty::desc two = ty::rec("f0", 0, ty::var("t"), "f1", 8, ty::var("t"));
  ty::desc f   = end;
  for (size_t i = 0; i < depth; ++i) {
    f = ty::prim("datetime", ty::fn("t", ty::app(f, two)));
  }
  return ty::app(f, ty::prim("long"));
}

static const char* typeBudgetCases[] = {
  "twice.datetime", "twice.slmap", "twice.fseq", "twice.fileref",
  "print.unregistered", "print.arity", "end.fn",
  "once", "many", "together", "plain", "padded", "redefined", nullptr
};

static void makeTypeBudgetData(const std::string& pfx) {
  auto mk = [&](const std::string& c, const std::function<void(imagefile*)>& fill) {
    imagefile* f = openFile(pfx + "." + c, false);
    try { fill(f); } catch (...) { closeFile(f); throw; }
    closeFile(f);
  };
  const size_t n = typeBudgetDepth;

  // refused: the work doubles at each of 40 levels
  mk("twice.datetime", [&](imagefile* f) { defineTyped(f, "v", appChain("datetime", twiceFn(), n)); });
  mk("twice.slmap",    [&](imagefile* f) { defineTyped(f, "v", appChain("slmap",    twiceFn(), n)); });
  mk("twice.fseq",     [&](imagefile* f) { defineTyped(f, "v", appChain("fseq",     twiceFn(), n)); });
  // (a file reference reads its argument as well as its representation, so
  // one use of the parameter is enough here)
  mk("twice.fileref",  [&](imagefile* f) { defineTyped(f, "v", appChain("fileref",  ty::fn("t", ty::var("t")), n)); });

  // refused: nothing to walk, but an error message that doubles at each level
  mk("print.unregistered", [&](imagefile* f) { defineTyped(f, "v", sharedArgChain(ty::prim("NoSuchType", ty::fn("t", ty::prim("long"))), n)); });
  mk("print.arity",        [&](imagefile* f) { defineTyped(f, "v", sharedArgChain(ty::prim("datetime",   ty::fn("t", "u", ty::prim("long"))), n)); });
  // refused: the same argument, searched for free variables on its way into
  // another function
  mk("end.fn", [&](imagefile* f) { defineTyped(f, "v", sharedArgChain(ty::prim("datetime", ty::fn("t", ty::fn("u", ty::var("t")))), n)); });

  // opens: 40 levels of a function that uses its parameter once
  mk("once", [&](imagefile* f) { defineTyped(f, "v", appChain("Wrap", ty::fn("t", ty::var("t")), n)); });

  // opens: many variables, each cheap (a few of them 6 levels of doubling)
  mk("many", [&](imagefile* f) {
    for (size_t i = 0; i < 400; ++i) {
      if (i % 100 == 0) {
        defineTyped(f, "v" + std::to_string(i), appChain("Wrap", twiceFn(), 6), static_cast<int64_t>(i), 64 * sizeof(int64_t));
      } else {
        defineTyped(f, "v" + std::to_string(i), ty::rec("x", 0, ty::prim("long"), "y", 8, ty::prim("double")), static_cast<int64_t>(i), 16);
      }
    }
  });

  // variables that each fit a budget that all of them together do not
  mk("together", [&](imagefile* f) {
    for (size_t i = 0; i < 20; ++i) {
      defineTyped(f, "v" + std::to_string(i), appChain("Wrap", twiceFn(), 6), static_cast<int64_t>(i), 64 * sizeof(int64_t));
    }
  });

  // one variable, and the same one where the file has more to say about it
  // than its type: a description stored with 32KB after its end, and 2000
  // definitions that the last one replaces
  mk("plain", [&](imagefile* f) { defineTyped(f, "v", appChain("Wrap", twiceFn(), 6), 42, 64 * sizeof(int64_t)); });
  mk("padded", [&](imagefile* f) {
    size_t sz   = 64 * sizeof(int64_t);
    size_t dloc = findSpace(f, pagetype::data, sz, alignof(int64_t));
    bytes  td   = ty::encoding(appChain("Wrap", twiceFn(), 6));
    td.resize(td.size() + 32768, 0);
    addBinding(f, "v", td, dloc);
    auto* p = reinterpret_cast<uint8_t*>(mapFileData(f, dloc, sz));
    memset(p, 0, sz);
    int64_t x = 42;
    memcpy(p, &x, sizeof(x));
    unmapFileData(f, p, sz);
  });
  mk("redefined", [&](imagefile* f) {
    for (size_t i = 0; i < 2000; ++i) {
      defineTyped(f, "v", ty::rec("x", 0, ty::prim("long"), "y", 8, ty::prim("double")), static_cast<int64_t>(i), 16);
    }
    defineTyped(f, "v", appChain("Wrap", twiceFn(), 6), 42, 64 * sizeof(int64_t));
  });
}

static void makeTypeBudgetScript(const std::string& path) {
  static const char script[] = R"SCRIPT(
import sys
import fregion

pfx = sys.argv[1]

class RepReader:
  def __init__(self,renv,ty):
    self.r = fregion.makeReader(renv,ty)
  def read(self,m,o):
    return self.r.read(m,o)
fregion.FRegion.addType("Wrap", lambda renv, ty, repty: RepReader(renv,repty))

# count the steps that opening a file takes
steps = [0]
charge = fregion.chargeTypeSteps
def countingCharge(n):
  steps[0] += n
  charge(n)
fregion.chargeTypeSteps = countingCharge

def fopen(case):
  steps[0] = 0
  try:
    return fregion.FRegion(pfx + '.' + case)
  finally:
    if (fregion.typeStepsLeft() != None):
      print('FAIL ' + case + ' -> steps still counted after FRegion(): ' + str(fregion.typeStepsLeft())); sys.exit(1)

def expect_refused(case):
  try:
    fopen(case)
  except Exception as ex:
    if (not('too complex' in str(ex) and 'maxTypeSteps' in str(ex))):
      print('FAIL ' + case + ' -> ' + str(ex)[0:200]); sys.exit(1)
    print('ok ' + case + ' -> refused after ' + str(steps[0]) + ' steps: ' + str(ex)); return
  print('FAIL ' + case + ' -> opened'); sys.exit(1)

def expect_opens(case):
  try:
    f = fopen(case)
  except Exception as ex:
    print('FAIL ' + case + ' -> ' + str(ex)[0:200]); sys.exit(1)
  print('ok ' + case + ' -> opened in ' + str(steps[0]) + ' steps')
  return f

dflt = (fregion.maxTypeSteps, fregion.maxTypeStepsPerNode)

# refused with the budget that a file gets by default
expect_refused('twice.datetime')
expect_refused('print.unregistered')

# the others double the same way, so a smaller budget says as much in less time
fregion.maxTypeSteps = 50000
for case in ['twice.slmap', 'twice.fseq', 'twice.fileref', 'print.arity', 'end.fn']:
  expect_refused(case)
fregion.maxTypeSteps = dflt[0]

f = expect_opens('once')
if (f.v != 42):
  print('FAIL once -> expected f.v=42 but f.v=' + str(f.v)); sys.exit(1)

f = expect_opens('many')
if (f.v101.x != 101 or f.v399.x != 399 or f.v300.f0.f0.f0.f0.f0.f0 != 300):
  print('FAIL many -> unexpected values'); sys.exit(1)

# nothing is counted when values are read
steps[0] = 0
if (f.v101.x != 101 or steps[0] != 0 or fregion.typeStepsLeft() != None):
  print('FAIL many -> ' + str(steps[0]) + ' steps counted while reading'); sys.exit(1)

# the budget is the module's to set: with next to none, the same file is refused
fregion.maxTypeSteps, fregion.maxTypeStepsPerNode = (100, 0)
expect_refused('many')
fregion.maxTypeSteps, fregion.maxTypeStepsPerNode = dflt

# there is one budget for a whole file, not one for each of its variables: 20
# variables that take the same steps each are refused by a budget that would
# do for 10 of them, and opened by one that does for all 20
expect_opens('together')
each = steps[0] // 20
fregion.maxTypeSteps, fregion.maxTypeStepsPerNode = (10 * each, 0)
expect_refused('together')
fregion.maxTypeSteps = 21 * each
expect_opens('together')
fregion.maxTypeSteps, fregion.maxTypeStepsPerNode = dflt

# the budget grows with the types decoded from a file, and with nothing else:
# 32KB of padding after a description, or 2000 definitions that a later one
# replaced, don't open a file that is refused without them
f = expect_opens('plain')
need = steps[0]
nodes = fregion.meta(f).v.typeNodes
for case in ['padded', 'redefined']:
  f = expect_opens(case)
  if (steps[0] != need or fregion.meta(f).v.typeNodes != nodes or f.v.f0.f0.f0.f0.f0.f0 != 42):
    print('FAIL ' + case + ' -> expected to open as the plain file does, in ' + str(need) + ' steps: ' + str(steps[0])); sys.exit(1)

# (enough for 4 steps for each type decoded, where the padding is more than a
# byte for each step needed, and the replaced definitions more than a type for
# each 4 steps needed)
if (need < 8 * nodes or need > 32768 or need > 4 * 3 * 2000):
  print('FAIL plain -> the test files do not suit ' + str(need) + ' steps and ' + str(nodes) + ' types'); sys.exit(1)
fregion.maxTypeSteps, fregion.maxTypeStepsPerNode = (need - 4 * nodes - 1, 4)
for case in ['plain', 'padded', 'redefined']:
  expect_refused(case)
fregion.maxTypeSteps = need - 4 * nodes
for case in ['plain', 'padded', 'redefined']:
  expect_opens(case)
fregion.maxTypeSteps, fregion.maxTypeStepsPerNode = dflt

print('type description budget enforced')
sys.exit(0)
)SCRIPT";

  std::ofstream f(path.c_str());
  f << script;
}
#endif

TEST(Python, FRegionBoundsTypeDescriptionWork) {
#if !defined(PYTHON_EXECUTABLE) or !defined(SCRIPT_DIR)
  std::cout << "Warning: no python compatibility tests will be run" << std::endl;
#else
  auto pfx = mkFName("db");
  auto py  = mkFName("py");
  auto cleanup = [&]() {
    unlink(py.c_str());
    unlink(pfx.c_str());
    for (const char** c = typeBudgetCases; *c != nullptr; ++c) {
      unlink((pfx + "." + *c).c_str());
    }
  };
  try {
    makeTypeBudgetData(pfx);
    makeTypeBudgetScript(py);

    PythonProc p(DEF_STR(PYTHON_EXECUTABLE), DEF_STR(SCRIPT_DIR), py, pfx);
    EXPECT_EQ(p.run(), 0);

    cleanup();
  } catch (...) {
    cleanup();
    throw;
  }
#endif
}
