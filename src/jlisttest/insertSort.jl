void printDoubleList(jlist<double> l) {
  jlist<double> it = l.iterator();
  printString_("[");
  while (!it.empty()) {
    printDouble_(it.pop());
    if (!it.empty()) printString_(", ");
  }
  printString("]");
}


void insertsort(jlist<double> l) {
  int s = 1;
  while (s < l.length()) {
    double x = l.remove(s);
    jlist<double> it = l.iterator();
    int t = 0;
    while (t < s && it.pop() < x) t++;
    l.insert(t, x);
    s++;
  }
}

int main() {
  jlist<double> lst = <double>[2.4, 3.0, 0.1, 7.5, 5.9, 5.2, 9.7, 4.3];
  insertsort(lst);
  printDoubleList(lst);
  return 0;
}
