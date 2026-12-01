/********
 * trie : a basic prefix-tree data structure
 *******/

#ifndef HOBBES_UTIL_TRIE_HPP_INCLUDED
#define HOBBES_UTIL_TRIE_HPP_INCLUDED

#include <vector>
#include <hobbes/reflect.H>

namespace hobbes {

template <typename K, typename V, typename KMap>
  struct prefix_tree_node {
    using SubkeyMap = typename KMap::template map<prefix_tree_node<K, V, KMap> *>::type;
    using MaybeV = variant<unit, V>;

    ~prefix_tree_node() {
      for (typename SubkeyMap::const_iterator c = this->children.begin(); c != this->children.end(); ++c) {
        delete c->second;
      }
    }

    SubkeyMap children;
    MaybeV    value;

    void values(std::vector<V>* vs) const {
      if (const V* v = get<V>(this->value)) {
        vs->push_back(*v);
      }

      for (auto c = this->children.begin(); c != this->children.end(); ++c) {
        c->second->values(vs);
      }
    }

    bool hasValue() const {
      if (get<V>(this->value) != nullptr) {
        return true;
      }
      for (const auto& c : this->children) {
        if (c.second->hasValue()) {
          return true;
        }
      }
      return false;
    }
  };

template <typename K, typename V, typename KMap>
  class prefix_tree {
  private:
    using node_t = prefix_tree_node<K, V, KMap>;
    node_t* root;

    template <typename KIter>
      node_t* makeNode(KIter begin, KIter end) {
        node_t* r = this->root;
        for (KIter i = begin; i != end; ++i) {
          node_t*& nr = r->children[*i];
          if (!nr) {
            nr = new node_t;
          }
          r = nr;
        }
        return r;
      }

    template <typename KIter>
      const node_t* findNode(KIter begin, KIter end) const {
        const node_t* r = this->root;
        for (KIter i = begin; i != end; ++i) {
          auto c = r->children.find(*i);
          if (c == r->children.end()) {
            return nullptr;
          } else {
            r = c->second;
          }
        }
        return r;
      }
  public:
    prefix_tree() : root(new node_t) {
    }

    ~prefix_tree() {
      delete this->root;
    }

    // the tree owns its nodes through one raw root pointer, so a copy would
    // free them twice
    prefix_tree(const prefix_tree&) = delete;
    prefix_tree& operator=(const prefix_tree&) = delete;

    void clear() {
      node_t* fresh = new node_t; // before the old tree goes, so a failed allocation leaves it intact
      delete this->root;
      this->root = fresh;
    }

    template <typename KIter>
      void insert(KIter begin, KIter end, const V& v) {
        makeNode(begin, end)->value = v;
      }

    template <typename KIter>
      V* lookup(KIter begin, KIter end) const {
        const node_t* n = findNode(begin, end);
        return n ? const_cast<V*>(get<V>(n->value)) : nullptr;
      }

    void insert(const std::vector<K>& k, const V& v) {
      insert(k.begin(), k.end(), v);
    }

    V* lookup(const std::vector<K>& k) const {
      return lookup(k.begin(), k.end());
    }

    using ValueSeq = std::vector<V>;
    void values(ValueSeq* vs) const {
      this->root->values(vs);
    }

    ValueSeq values() const {
      ValueSeq vs;
      values(&vs);
      return vs;
    }

    // true when no key sequence has a value; stops at the first value found
    // rather than collecting them all as values().empty() would
    bool empty() const {
      return !this->root->hasValue();
    }

    // support incremental search
    using point_t = void *;
    point_t rootPoint() const { return this->root; }

    point_t moveTo(const K& k, point_t base) const {
      const node_t* n = reinterpret_cast<node_t*>(base);
      auto c = n->children.find(k);
      return (c == n->children.end()) ? 0 : c->second;
    }

    using KeySeq = std::vector<K>;
    void keysAt(KeySeq* ks, point_t base) const {
      const node_t* n = reinterpret_cast<node_t*>(base);

      for (typename node_t::SubkeyMap::const_iterator c = n->children.begin(); c != n->children.end(); ++c) {
        ks->push_back(c->first);
      }
    }

    KeySeq keysAt(point_t base) const {
      KeySeq r;
      keysAt(base, &r);
      return r;
    }

    using KeyPoint = std::pair<K, point_t>;
    using KeyPointSeq = std::vector<KeyPoint>;
    void keyPointsAt(KeyPointSeq* kps, point_t base) const {
      const node_t* n = reinterpret_cast<node_t*>(base);

      for (auto c = n->children.begin(); c != n->children.end(); ++c) {
        kps->push_back(KeyPoint(c->first, c->second));
      }
    }

    V* valueAt(point_t base) const {
      return get<V>(reinterpret_cast<node_t*>(base)->value);
    }
  };

}

#endif

