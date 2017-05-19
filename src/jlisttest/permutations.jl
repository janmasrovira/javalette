void printIntList(jlist<int> l) {
  jlist<int> it = l.iterator();
  printString_("[");
  while (!it.empty()) {
    printInt_(it.pop());
    if (!it.empty()) printString_(", ");
  }
  printString("]");
}

jlist<jlist<int>> concatLists(jlist<jlist<jlist<int>>> ls) {
  jlist<jlist<int>> r = <jlist<int>>[ ];
  jlist<jlist<jlist<int>>> it = ls.iterator();
  while (!it.empty()) r.concat(it.pop());
  return r;
}

jlist<jlist<int>> permutations(jlist<int> l) {
  if (l.empty()) return <jlist<int>> [l];
  return concatLists ([ jlist<jlist<int>> : pc |
           int i <- [0..l.length() - 1]
           , jlist<int> c = l.shallowCopy()
           , int x = c.remove(i)
           , jlist<jlist<int>> pc = [ jlist<int> :
                                      with pci { pci.cons(x);  }
                                      | jlist<int> pci <- permutations(c) ]
           ]);
}

int main() {
  int n = 4;
  for (jlist<int> p : permutations([1..n]).toArray())
    printIntList(p);
  return 0;
}
