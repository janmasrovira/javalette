jlist<jlist<int>> powerSet(jlist<int> s) {
  if (s.empty()) return <jlist<int>>[ <int>[ ] ];
  int x = s.head();
  jlist<int> t = s.iterator();
  t.vpop();
  jlist<jlist<int>> x0 = powerSet(t);
  jlist<jlist<int>> x1 = powerSet(t);
  jlist<jlist<int>> it = x1.iterator();
  while (!it.empty()) {
    it.head().cons(x);
    it.vpop();
  }
  x1.concat(x0);
  return x1;
}

void printSets(jlist<jlist<int>> p) {
  jlist<jlist<int>> iti = p.iterator();
  while (!iti.empty()) {
    jlist<int> itj = iti.pop().iterator();
    printString_("{");
    while(!itj.empty()) {
      printInt_(itj.pop());
      if (!itj.empty()) printString_(", ");
    }
    printString("}");
  }
}

int main() {
  jlist<int> l = [1..5];
  jlist<jlist<int>> p = powerSet(l);
  printInt(p.length());
  printSets(p);
  return 0;
}
