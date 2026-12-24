#include "test.H"
#include <hobbes/hobbes.H>
#include <hobbes/util/str.H>
#include <hobbes/util/time.H>
#include <atomic>
#include <limits>
#include <string>
#include <thread>
#include <vector>

using namespace hobbes;

TEST(Time, ReadTimespan) {
  EXPECT_EQ(readTimespan(std::string("456us")), 456L);
  EXPECT_EQ(readTimespan(std::string("200ms")), 200L * 1000);
  EXPECT_EQ(readTimespan(std::string("5s")),    5L * 1000000);
  EXPECT_EQ(readTimespan(std::string("20m")),   20L * 60 * 1000000);
  EXPECT_EQ(readTimespan(std::string("3min")),  3L * 60 * 1000000);
  EXPECT_EQ(readTimespan(std::string("2h")),    2L * 60 * 60 * 1000000);
  EXPECT_EQ(readTimespan(std::string("2hour")), 2L * 60 * 60 * 1000000);
  EXPECT_EQ(readTimespan(std::string("4d")),    4L * 24 * 60 * 60 * 1000000);
  EXPECT_EQ(readTimespan(std::string("4day")),  4L * 24 * 60 * 60 * 1000000);

  EXPECT_EQ(readTimespan(std::string("4day2h3m30s200ms456us")),
            (4L * 24 * 60 * 60 + 2L * 60 * 60 + 3L * 60 + 30) * 1000000 + 200L * 1000 + 456);

  // an unrecognized unit counts as microseconds, and no digits at all is zero
  EXPECT_EQ(readTimespan(std::string("7")),   7L);
  EXPECT_EQ(readTimespan(std::string("")),    0L);
  EXPECT_EQ(readTimespan(std::string("xyz")), 0L);

  str::seq ss;
  ss.push_back("1h");
  ss.push_back("30m");
  EXPECT_EQ(readTimespan(ss), 90L * 60 * 1000000);
}

TEST(Time, ReadTimespanSaturates) {
  // timespan literals come out of arbitrary source text, so readTimespan has to
  // stay defined on absurd input rather than overflow. Every term is
  // non-negative, so an out-of-range result saturates at the largest timespan.
  static const long maxts = std::numeric_limits<long>::max();

  // more digits than a 64 bit count can hold
  EXPECT_EQ(readTimespan(std::string("99999999999999999999day")), maxts);

  // in range as a count, out of range once scaled by its unit
  EXPECT_EQ(readTimespan(std::string("9223372036854775807day")), maxts);

  // in range term by term, out of range summed within one literal...
  EXPECT_EQ(readTimespan(std::string("9223372036854775807us9223372036854775807us")), maxts);

  // ...and out of range summed across adjacent literals
  str::seq ss;
  ss.push_back("9223372036854775807us");
  ss.push_back("9223372036854775807us");
  EXPECT_EQ(readTimespan(ss), maxts);
}

TEST(Time, ShowTimeAndDateTime) {
  // these times are made from local clock readings, so what they show is the same in every time zone
  EXPECT_EQ(showDateTime(mkDateTime(2024, 3, 5, 13, 4, 5, 6789)),      std::string("2024-03-05T13:04:05.006789"));
  EXPECT_EQ(showDateTime(mkDateTime(2015, 1, 1, 1, 0, 0, 0)),          std::string("2015-01-01T01:00:00.000000"));
  EXPECT_EQ(showDateTime(mkDateTime(1999, 12, 31, 23, 59, 59, 999999)), std::string("1999-12-31T23:59:59.999999"));
  EXPECT_EQ(showDateTime(readDateTime("1980-05-19T15:34:57.123456")),   std::string("1980-05-19T15:34:57.123456"));

  // before 1970 the microseconds are counted back from the next second
  EXPECT_EQ(showDateTime(mkDateTime(1960, 6, 15, 12, 0, 0, 0) + 500000), std::string("1960-06-15T12:00:00.500000"));
  EXPECT_EQ(showDateTime(mkDateTime(1960, 6, 15, 12, 0, 0, 0) - 1),      std::string("1960-06-15T11:59:59.999999"));

  EXPECT_EQ(showTime(mkTime(1, 2, 3, 45)),         std::string("01:02:03.000045"));
  EXPECT_EQ(showTime(mkTime(15, 34, 57, 123456)),  std::string("15:34:57.123456"));
  EXPECT_EQ(showTime(readTime("23:59:59.999")),    std::string("23:59:59.999000"));

  EXPECT_EQ(showTime(timeFromDateTime(mkDateTime(2024, 3, 5, 13, 4, 5, 6789))), std::string("13:04:05.006789"));
  EXPECT_EQ(showDateTime(dateFromDateTime(mkDateTime(2024, 3, 5, 13, 4, 5, 6789))), std::string("2024-03-05T00:00:00.000000"));
}

TEST(Time, ThreadsShowingTimesAtOnceEachGetTheirOwn) {
  // each thread shows a different day and hour again and again; none may ever see another's
  static const size_t threadCount = 8;
  static const size_t rounds      = 2000;

  std::atomic<size_t> wrong(0);
  std::vector<std::thread> ts;
  for (size_t i = 0; i < threadCount; ++i) {
    ts.emplace_back([&wrong, i]() {
      const int         n  = 10 + static_cast<int>(i);
      const std::string ns = str::from(n);
      const long        dt = mkDateTime(2024, 3, n, n, 30, 15, 0);
      const long        tod = mkTime(n, 30, 15, 0);
      const std::string wantDT = "2024-03-" + ns + "T" + ns + ":30:15.000000";
      const std::string wantT  = ns + ":30:15.000000";

      for (size_t k = 0; k < rounds; ++k) {
        if (showDateTime(dt) != wantDT)                { ++wrong; }
        if (showTime(tod) != wantT)                    { ++wrong; }
        if (showTime(timeFromDateTime(dt)) != wantT)   { ++wrong; }
      }
    });
  }
  for (auto& t : ts) { t.join(); }
  EXPECT_EQ(wrong.load(), size_t(0));
}

TEST(Time, StrftimeBindingFormatsLocalTime) {
  cc c;
  auto fmt  = c.compileFn<const array<char>*(long)>("x", "strftime(\"%Y-%m-%d %H:%M:%S.%us\", x)");
  auto wide = c.compileFn<const array<char>*(long)>("x", "strftime(concat(repeat(\"%Y-%m-%d \", 30L)), x)");
  auto none = c.compileFn<const array<char>*(long)>("x", "strftime(\"\", x)");

  EXPECT_EQ(makeStdString(fmt(mkDateTime(2024, 3, 5, 13, 4, 5, 6789))), std::string("2024-03-05 13:04:05.006789"));
  EXPECT_EQ(makeStdString(fmt(mkDateTime(1999, 12, 31, 23, 59, 59, 0))), std::string("1999-12-31 23:59:59.000000"));

  // a result that would not fit in the 256 byte buffer is cut short (how short is up to the C library),
  // and an empty format gives an empty string
  std::string full;
  for (size_t i = 0; i < 30; ++i) { full += "2024-03-05 "; }
  const std::string cut = makeStdString(wide(mkDateTime(2024, 3, 5, 13, 4, 5, 0)));
  EXPECT_TRUE(cut.size() >= 253 && cut.size() < 256);
  EXPECT_EQ(cut, full.substr(0, cut.size()));
  EXPECT_EQ(makeStdString(none(mkDateTime(2024, 3, 5, 13, 4, 5, 0))), std::string(""));
}
