#include "test.H"
#include "format.H"
#include <getopt.h>
#include <hobbes/util/perf.H>
#include <fstream>
#include <cstdio>
#include <cstring>
#if defined(__SANITIZE_ADDRESS__)
extern "C" {
size_t __sanitizer_get_current_allocated_bytes();
size_t __sanitizer_get_heap_size();
size_t __sanitizer_get_free_bytes();
size_t __sanitizer_get_unmapped_bytes();
}
#  define DIAG_ASAN 1
#endif

// DIAGNOSTIC ONLY (do not merge): one line of memory figures per test
static void diagMem(const std::string& group, const std::string& test) {
  long rss=0, hwm=0, anon=0, file=0, shm=0, swap=0, threads=0;
  if (FILE* f = fopen("/proc/self/status", "r")) {
    char line[256];
    while (fgets(line, sizeof(line), f)) {
      sscanf(line, "VmRSS: %ld", &rss); sscanf(line, "VmHWM: %ld", &hwm);
      sscanf(line, "RssAnon: %ld", &anon); sscanf(line, "RssFile: %ld", &file);
      sscanf(line, "RssShmem: %ld", &shm); sscanf(line, "VmSwap: %ld", &swap);
      sscanf(line, "Threads: %ld", &threads);
    }
    fclose(f);
  }
  long maps = 0;
  if (FILE* f = fopen("/proc/self/maps", "r")) {
    int c; while ((c = fgetc(f)) != EOF) { if (c == '\n') ++maps; }
    fclose(f);
  }
  long alloc=-1, heap=-1, freeb=-1, unmapped=-1;
#ifdef DIAG_ASAN
  alloc = static_cast<long>(__sanitizer_get_current_allocated_bytes() >> 20);
  heap = static_cast<long>(__sanitizer_get_heap_size() >> 20);
  freeb = static_cast<long>(__sanitizer_get_free_bytes() >> 20);
  unmapped = static_cast<long>(__sanitizer_get_unmapped_bytes() >> 20);
#endif
  std::cout << "MEM " << group << "/" << test
            << " rssMB=" << rss/1024 << " hwmMB=" << hwm/1024 << " anonMB=" << anon/1024
            << " fileMB=" << file/1024 << " shmMB=" << shm/1024 << " swapMB=" << swap/1024
            << " threads=" << threads << " maps=" << maps
            << " asanAllocMB=" << alloc << " asanHeapMB=" << heap
            << " asanFreeMB=" << freeb << " asanUnmappedMB=" << unmapped << std::endl;
}

TestCoord& TestCoord::instance() {
  static TestCoord tc;
  return tc;
}

bool TestCoord::installTest(const std::string& group, const std::string& test, PTEST pf) {
  this->tests[group].push_back(std::make_pair(test, pf));
  this->results[group].push_back(Result(test));
  return true;
}

std::set<std::string> TestCoord::testGroupNames() const {
  std::set<std::string> r;
  for (const auto& g : this->tests) {
    r.insert(g.first);
  }
  return r;
}

int TestCoord::runTestGroups(const Args& args) {
  std::vector<std::string> failures;
  const auto & groups = args.tests;

  auto updateTerminal = [&failures](const std::string& name, const Result& result) {
    std::cout << "    " << name;
    if (result.status == Result::Status::Pass) {
      std::cout << " SUCCESS ";
    } else if (result.status == Result::Status::Fail) {
      std::cout << " FAIL ";
      failures.push_back(result.error);
    }
    std::cout << "(" << hobbes::describeNanoTime(result.duration) << ")" << std::endl;
  };

  std::cout << "Running " << groups.size() << " group" << (groups.size() == 1 ? "" : "s") << " of tests" << std::endl
            << "---------------------------------------------------------------------" << std::endl
            << std::endl;

  long tt0 = hobbes::tick();
  for (const auto& gn : groups) {
    auto gi = this->tests.find(gn);
    if (gi == this->tests.end()) {
      // a failure, not just a message: ctest runs each group by name, and a
      // name that matches nothing would otherwise pass having run nothing
      std::cout << "ERROR: no test group named '" << gn << "' exists" << std::endl;
      failures.push_back("no test group named '" + gn + "' exists");
      continue;
    }
    const auto& g = gi->second;
    auto & r = this->results[gn];

    std::cout << "  " << gn << " (" << g.size() << " test" << (g.size() == 1 ? "" : "s") << ")" << std::endl
              << "  ---------------------------------------------------------" << std::endl;

    long gt0 = hobbes::tick();
    for (size_t i = 0; i < g.size(); ++i) {
      const auto & t = g[i];
      auto & result = r[i];
      long t0 = hobbes::tick();
      try {
        t.second();
        result.record(Result::Status::Pass, hobbes::tick() - t0);
      } catch (std::exception& ex) {
        result.record(Result::Status::Fail, hobbes::tick() - t0, "[" + gn + "/" + t.first + "]: " + ex.what());
      }
      updateTerminal(t.first, result);
      diagMem(gn, t.first);
    }
    std::cout << "  ---------------------------------------------------------" << std::endl
              << "  " << hobbes::describeNanoTime(hobbes::tick()-gt0) << std::endl
              << std::endl;
  }
  std::cout << "---------------------------------------------------------------------" << std::endl
            << hobbes::describeNanoTime(hobbes::tick()-tt0) << std::endl;

  if (!failures.empty()) {
    std::cout << "\n\nFAILURE" << (failures.size() == 1 ? "" : "S") << ":" << std::endl
              << "---------------------------------------------------------------------" << std::endl;
    for (const auto& failure : failures) {
      std::cout << failure << std::endl;
    }
  }

  if (const auto* path = args.report) {
    std::ofstream outfile(path, std::ios::out | std::ios::trunc);
    if (outfile) {
      outfile << toJSON();
      std::cout << "JSON report generated: " << path << std::endl;
    } else {
      std::cerr << "error in generating JSON report: " << strerror(errno) << std::endl;
    }
  }

  return static_cast<int>(failures.size());
}

std::string TestCoord::toJSON() {
  std::ostringstream os;
  showJSON(std::vector<GroupedResults::value_type>(results.begin(), results.end()), os);
  return os.str();
}

void listTest() {
  for (const auto & test : TestCoord::instance().testGroupNames()) {
    std::cout << test << std::endl;
  }
}

void usage() {
  std::cout << "hobbes-test [--list_tests][--tests <name> [--tests <name>...][--json <path>]]" << std::endl;
}

Args parseArgs(int argc, char** argv) {
  static const struct option options[] = {
    {"help",       no_argument,       nullptr, 'h'},
    {"list_tests", no_argument,       nullptr, 'l'},
    {"tests",      required_argument, nullptr, 't'},
    {"json",       required_argument, nullptr, 'r'},
    {nullptr,            no_argument,       nullptr, ' '}
  };

  Args args;
  int key;
  while ((key = getopt_long(argc, argv, "hlt:r:", options, nullptr)) != -1) {
    switch (key) {
      case 'l': listTest(); exit(EXIT_SUCCESS);
      case 't': args.tests.insert(optarg); break;
      case 'r': args.report = optarg; break;
      case 'h':
      case '?':
      default: usage(); exit(EXIT_SUCCESS);
    }
  }
  if (args.tests.empty()) {
    args.tests = TestCoord::instance().testGroupNames();
  }
  return args;
}

int main(int argc, char** argv) {
  return TestCoord::instance().runTestGroups(parseArgs(argc, argv));
}

