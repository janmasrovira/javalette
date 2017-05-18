int main() {
  jlist<int> lst1 = <int>[1,2,3];
  jlist<int> lst2 = lst1; // aliasing
  printInt(lst1.length()); // 3
  int void_ = lst1.pop();
  printInt(lst2.length()); // 2
  printString("----");

  lst1 = <int>[1,2,3];
  lst2 = lst1.iterator();
  printInt(lst1.length()); // 3
  void_ = lst1.pop();
  printInt(lst2.length()); // 3
  printString("----");

  lst1 = <int>[1,2,3];
  lst2 = lst1.iterator();
  printInt(lst1.length()); // 3
  void_ = lst1.remove(lst1.length() - 1);
  printInt(lst2.length()); // 2
  printString("----");


  lst1 = <int>[1,2,3];
  lst2 = lst1.shallowCopy();
  printInt(lst1.length()); // 3
  void_ = lst1.remove(lst1.length() - 1);
  printInt(lst2.length()); // 3
  printString("----");

  jlist<jlist<int>> lst3 = <jlist<int>>[ <int>[1] ];
  jlist<jlist<int>> lst4 = lst3.shallowCopy();
  lst3.head().vpop();
  printInt(lst4.head().length()); // 0
  printString("----");

  return 0;
}
