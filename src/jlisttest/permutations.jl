void printIntList(List<int> l) {
  List<int> it = l.iterator();
  printString_("[");
  while (!it.empty()) {
    printInt_(it.pop());
    if (!it.empty()) printString_(", ");
  }
  printString("]");
}

List:<List<int>> concatLists(List<List<List<int>>> ls) {
  List<List<int>> r = <List<int>>[ ];
  List<List<List<int>>> it = ls.iterator();
  while (!it.empty()) r.concat(it.pop());
  return r;
}

List:<List<int>> permutations(List<int> l) {
  if (l.empty()) return <List<int>> [l];
  return concatLists ([ List<List<int>> : pc |
           int i <- [0..l.length() - 1]
           , List<int> c = l.shallowCopy()
           , int x = c.remove(i)
           , List<List<int>> pc = [ List<int> :
                                      with pci { pci.cons(x);  }
                                      | List<int> pci <- permutations(c) ]
           ]);
}

int main() {
  int n = 4;
  for (List<int> p : permutations([1..n]).toArray())
    printIntList(p);
  return 0;
}
