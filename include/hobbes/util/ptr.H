
#ifndef HOBBES_UTIL_PTR_HPP_INCLUDED
#define HOBBES_UTIL_PTR_HPP_INCLUDED

#include <hobbes/util/hash.H>
#include <functional>
#include <memory>
#include <tuple>
#include <vector>
#include <unordered_map>
#include <map>
#include <iostream>
#include <atomic>
#include <mutex>

namespace hobbes {

// the entries of a set of unique_refc_maps in the order they were made, which
// is the order to let go of them in (newest first)
//
// An entry is made after the entries its value refers to: those are its
// constructor arguments, or were interned while it was being constructed. And
// an entry stays referenced for as long as one made out of it is there. So
// going from the newest entry to the oldest, an unreferenced entry is erased
// and then, later in the same pass, so is everything only it was keeping,
// however deeply that nests. The maps' own order promises nothing of the
// kind: whether a constituent comes up after the entry that holds it is
// chance there, a pass erases a level or two, and a value nested n deep takes
// on the order of n passes over everything -- and whoever writes the value
// (source text, an encoded type description) chooses n.
class unique_refc_order {
public:
  // a map with entries in this order
  class entries {
  public:
    virtual ~entries() = default;

    // erase an entry of this map if nothing but this map refers to its value
    virtual bool release(void* entry) = 0;
  };

  // an entry was just made in a map (its address has to stay what it is until
  // that map's release() erases it)
  void add(entries* m, void* entry) {
    std::lock_guard<std::mutex> lock(this->mutex);
    this->order.push_back(Entry(m, entry));
  }

  // one pass, newest entry first: how many entries were erased
  size_t compact() {
    // one compaction at a time: two would each take some of the entries out
    // and put them back in an order that is no longer the order they were
    // made in. (The same thread may come back in, if letting go of a value
    // runs something that compacts: it finds only what was made since this
    // pass began, and this pass then puts the rest back in front of it.)
    std::lock_guard<std::recursive_mutex> one(this->compacting);

    // a map adds to this order with its own lock held, and release() takes a
    // map's lock: so take the entries out and go through them without this
    // order's lock, rather than hold it while asking for a map's
    Order es;
    {
      std::lock_guard<std::mutex> lock(this->mutex);
      es.swap(this->order);
    }

    size_t c = 0;
    auto kept = es.end();
    for (auto e = es.end(); e != es.begin();) {
      --e;
      if (e->first->release(e->second)) {
        ++c;
      } else {
        *--kept = *e;
      }
    }
    es.erase(es.begin(), kept);

    // whatever was made in the meantime is newer than all of these
    {
      std::lock_guard<std::mutex> lock(this->mutex);
      es.insert(es.end(), this->order.begin(), this->order.end());
      es.swap(this->order);
    }
    return c;
  }
private:
  using Entry = std::pair<entries*, void*>;
  using Order = std::vector<Entry>;

  std::recursive_mutex compacting;
  std::mutex mutex;
  Order order;
};

template <typename T, typename ... Args>
  class unique_refc_map : public unique_refc_order::entries {
  public:
    using object_type = T;

    // entries are erased by compacting the order they are made in (an entry
    // made before the map was given one is kept for good)
    void orderBy(unique_refc_order* o) {
      std::lock_guard<std::recursive_mutex> lock(mutex);
      this->order = o;
    }

    // returned by value rather than by reference into the map: release() can
    // erase an entry from another thread as soon as the lock is released, and
    // a reference handed out here would then be to storage that is gone. A
    // copy is a reference of its own, which also keeps the entry from being
    // the one release() erases while the caller still holds it.
    std::shared_ptr<T> get(const std::function<T*(Args...)>& mk, const Args&... args) {
      std::lock_guard<std::recursive_mutex> lock(mutex);
      auto k = std::tuple<Args...>(args...);

      // where the key is or would go: a lookup and, when the key is new, the
      // place to put it, so that an insertion goes down the tree once
      auto at = this->values.lower_bound(k);
      if (at != this->values.end() && !(k < at->first) && at->second) {
        return at->second;
      }

      // constructing a type can intern the types it is made of, re-entering
      // this map (the mutex is recursive for that reason), and may intern this
      // very key on the way: so construct first, then put the key in and keep
      // whichever entry is there. An insertion keeps every iterator into a
      // std::map valid, and emplace_hint is right with any hint (a wrong one
      // only costs it a search), so the place found above is kept across mk()
      // -- unless mk() erased an entry, which could be the one it names.
      const size_t erasedBefore = this->erased;
      std::shared_ptr<T> made(mk(args...));
      const size_t sizeBefore = this->values.size();
      std::pair<typename Values::iterator, bool> slot;
      if (this->erased == erasedBefore) {
        auto it = this->values.emplace_hint(at, k, std::shared_ptr<T>());
        slot = std::make_pair(it, this->values.size() != sizeBefore);
      } else {
        slot = this->values.emplace(k, std::shared_ptr<T>());
      }
      if (slot.second && this->order != nullptr) {
        // (an entry of a std::map keeps its address until it is erased)
        try {
          this->order->add(this, &*slot.first);
        } catch (...) {
          // an entry that is not in the order would never be let go of
          this->values.erase(slot.first);
          ++this->erased;
          throw;
        }
      }
      if (!slot.first->second) {
        slot.first->second = made;
      }
      return slot.first->second;
    }

    bool release(void* entry) override {
      std::lock_guard<std::recursive_mutex> lock(mutex);
      auto* e = static_cast<Entry*>(entry);
      if (e->second.use_count() != 1) {
        return false;
      }
      this->values.erase(this->values.find(e->first));
      ++this->erased;
      return true;
    }
  private:
    std::recursive_mutex mutex;

    // an ordered map, not a hash table. The keys are the constructor arguments
    // of types, and they can come straight from a peer or a file: type-level
    // numbers, names, the fields of a record in an encoded type description.
    // genHash is predictable (std::hash is the identity on integers in
    // libstdc++, and has a fixed seed on strings), so whoever chose the keys
    // could put them all in one bucket and have every lookup walk every entry.
    // A lookup here takes a logarithmic number of comparisons whatever the
    // keys are.
    using Values = std::map<std::tuple<Args...>, std::shared_ptr<T>>;
    using Entry  = typename Values::value_type;
    Values values;
    unique_refc_order* order = nullptr;

    // how many entries have been erased, which get() checks to tell whether
    // an iterator it holds across constructing a value may have gone
    size_t erased = 0;
  };

template <size_t i, typename ... UniqueRefcMaps>
  inline typename std::enable_if<i == sizeof...(UniqueRefcMaps)>::type orderAll(std::tuple<UniqueRefcMaps...>&, unique_refc_order*) {
  }

template <size_t i, typename ... UniqueRefcMaps>
  inline typename std::enable_if<i < sizeof...(UniqueRefcMaps)>::type orderAll(std::tuple<UniqueRefcMaps...>& ms, unique_refc_order* o) {
    std::get<i>(ms).orderBy(o);
    orderAll<i+1, UniqueRefcMaps...>(ms, o);
  }

template <size_t i, typename T, typename ... Ts>
  struct TypeIndex {
    static const size_t value = i;
  };

template <size_t i, typename T, typename ... Ts>
  struct TypeIndex<i, T, T, Ts...> {
    static const size_t value = i;
  };

template <size_t i, typename T, typename U, typename ... Ts>
  struct TypeIndex<i, T, U, Ts...> {
    static const size_t value = TypeIndex<i+1, T, Ts...>::value;
  };

template <typename ... UniqueRefcMaps>
  class unique_refc_maps {
  private:
    using RefcMaps = std::tuple<UniqueRefcMaps...>;
    RefcMaps refcMaps;
    unique_refc_order order;
  public:
    unique_refc_maps() {
      orderAll<0>(this->refcMaps, &this->order);
    }
    unique_refc_maps(const unique_refc_maps&) = delete;
    unique_refc_maps& operator=(const unique_refc_maps&) = delete;

    template <typename T>
      typename std::tuple_element<TypeIndex<0, T, UniqueRefcMaps...>::value, RefcMaps>::type& at() {
        return std::get<TypeIndex<0, T, UniqueRefcMaps...>::value>(this->refcMaps);
      }

    // erase every entry that nothing else refers to, and say how many that
    // was. A pass erases an unreferenced value together with what it was made
    // of, so a further pass finds something only where a value had come to
    // refer to one made after it (a result cached in it, say). 'passes', if
    // given, is set to the number of passes this took, the last of which
    // found nothing.
    size_t compact(size_t* passes = nullptr) {
      size_t tc = 0;
      size_t n  = 0;
      while (true) {
        size_t c = this->order.compact();
        ++n;
        tc += c;
        if (c == 0) break;
      }
      if (passes != nullptr) { *passes = n; }
      return tc;
    }
  };

template <typename V, typename U> V scast (U x)        { return static_cast<V>(x); }
template <typename V, typename U> V rcast (U x)        { return reinterpret_cast<V>(x); }
template <typename V, typename U> V crcast(const U* x) { return static_cast<V>(const_cast<U*>(x)); }

template <typename T>
  T align(T x, T m) {
    if (m == 0 || (x % m) == 0) {
      return x;
    } else {
      return (1 + (x / m)) * m;
    }
  }

template <typename T, typename S>
  const T* is(const S* s) {
    if (s && s->case_id() == T::type_case_id) {
      return static_cast<const T*>(s);
    } else {
      return nullptr;
    }
  }

template <typename T, typename S>
  T* isM(S* s) {
    if (s && s->case_id() == T::type_case_id) {
      return static_cast<T*>(s);
    } else {
      return nullptr;
    }
  }

template <typename T, typename S>
  T* is(const std::shared_ptr<S>& s) {
    return isM<T, S>(s.get());
  }

}

#endif
