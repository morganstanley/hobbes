#include <hobbes/util/str.H>
#include <hobbes/util/time.H>

#include "path.H"

#include <ctime>
#include <sstream>

namespace hog {

std::string instantiateDir(const std::string& groupName, const std::string& dir) {
  return instantiateDir(groupName, dir, ::time(nullptr));
}

std::string instantiateDir(const std::string& groupName, const std::string& dir, time_t now) {
  // instantiate group name
  std::string x = hobbes::str::replace<char>(dir, "$GROUP", groupName);

  // instantiate date
  // (into a tm of our own: each connection thread comes through here while other threads
  //  format log times, and the tm that the C library's localtime returns is shared between all of them)
  tm t;
  if (hobbes::localTime(now, &t)) {
    std::ostringstream ss;
    ss << t.tm_year + 1900 << "." << (t.tm_mon < 9 ? "0" : "") << t.tm_mon + 1 << "." << (t.tm_mday < 10 ? "0" : "") << t.tm_mday;
    x = hobbes::str::replace<char>(x, "$DATE", ss.str());
  }

  // that's all we will substitute
  return x;
}

}

