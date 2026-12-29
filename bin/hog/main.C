#include <hobbes/storage.H>
#include <hobbes/util/str.H>
#include <hobbes/util/codec.H>
#include <hobbes/util/time.H>

#include <map>
#include <stdexcept>
#include <string>
#include <vector>

#include <cerrno>
#include <cstring>

#include "config.H"
#include "local.H"
#include "batchsend.H"
#include "batchrecv.H"
#include "network.H"
#include "recovery.H"
#include "grouphost.H"
#include "session.H"
#include "stat.H"
#include "path.H"
#include "out.H"

#include <csignal>

namespace hog {

void run(const RunMode& m, const std::vector<std::string>& args) {
  out() << "hog running in mode : " << m << std::endl;
  const auto sessionHash = createSessionHash(hobbes::now(), hobbes::storage::thisProcThread());
  if (m.t == RunMode::batchrecv) {
    StatFile::directory = "./";
    out() << "hog stat file : " << StatFile::instance().filename() << std::endl;
    hog::StatFile::instance().log(hog::ProcessEnvironment{hobbes::now(), sessionHash, hobbes::string::from(m), args, hog::SessionType::Enum::Normal});
    pullRemoteDataT(m.dir, m.localport, m.consolidate, m.storageMode, m.maxSegmentBytes, m.maxSessionCost).join();
  } else if (!m.groups.empty()) {
    out() << "hog stat file : " << StatFile::instance().filename() << std::endl;
    hog::StatFile::instance().log(hog::ProcessEnvironment{hobbes::now(), sessionHash, hobbes::string::from(m), args, hog::SessionType::Enum::Normal});
    std::map<std::string, std::map<int, RegInfo>> registry;

    RetiredReaders retired;
    watchRetiredReaders(retired);

    for (const auto& g : m.groups) {
      try {
        out() << "install a monitor for the '" << g << "' group" << std::endl;
        runGroupHost(sessionHash, g, m, registry[g], retired);
      } catch (std::exception& ex) {
        out() << "error while installing a monitor for '" << g << "': " << ex.what() << std::endl;
        throw;
      }
    }

    hobbes::runEventLoop();
  }
}

}

static std::vector<std::string> argvToStrings(const char** ts, const int count) {
  std::vector<std::string> args;
  for (int i = 0; i < count; ++i) {
    args.emplace_back(std::string{ts[i]});
  }
  return args;
}

int main(int argc, const char** argv) {
  signal(SIGPIPE, SIG_IGN);
  try {
    auto m = hog::config(argc, argv);
    // nothing is sent or received before the transport has been chosen (and
    // recovery sends)
    if (m.t == hog::RunMode::batchrecv || m.t == hog::RunMode::batchsend) {
      hog::selectNetTransport(m.auth);
    }
    // Presumably we don't want to automatically recover and perform batchsend
    // when someone is trying to run local/batchrecv on a machine
    if (!m.skipRecovery && m.t == hog::RunMode::batchsend) {
      hog::detectFaultAndRecover();
    }
    hog::run(m, argvToStrings(argv, argc));

    return 0;
  } catch (std::exception& ex) {
    std::cerr << ex.what() << std::endl;
    return -1;
  }
}
