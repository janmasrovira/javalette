void printIntList(jlist<int> l) {
  jlist<int> it = l.iterator();
  printString_("[");
  while (!it.empty()) {
    printInt_(it.pop());
    if (!it.empty()) printString_(", ");
  }
  printString("]");
}


int main() {
  jlist<int> primes = <int>[ ];
  int n = 2;
  while (n < 50) {
    boolean b = true;
    jlist<int> it = primes.iterator();
    while (b && !it.empty() && it.head()*it.head() <= n)
      b = n%it.pop() != 0;
    if (b) primes.append(n);
    n++;
  }
  printIntList(primes);
  return 0;

}
