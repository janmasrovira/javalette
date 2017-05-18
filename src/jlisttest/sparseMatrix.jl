typedef struct pair_ * pair;

struct pair_ {
  int fst, snd;
};

void printPair(pair p) {
  printString_("(");
  printInt_(p->fst);
  printString_(", ");
  printInt_(p->snd);
  printString_(")");
}

jlist<pair>[] sparseArray(int[][] a) {
  jlist<pair>[] s = new jlist<pair>[a.length];
  int i = 0;
  while (i < a.length) {
    int j = a[0].length - 1;
    s[i] = new jlist<pair>;
    while (j >= 0) {
      if (a[i][j] != 0) {
        pair p = new pair_;
        p->fst = j;
        p->snd = a[i][j];
        jlist<pair> si = s[i];
        si.cons(p);
      }
      j--;
    }
    i++;
  }
  return s;
}

void printSparseArray(jlist<pair>[] sa) {
  int i = 0;
  while (i < sa.length){
    jlist<pair> it = sa[i].iterator();
    if (!it.empty()) {
      printString_("row ");
      printInt_(i);
      printString_(": ");
      while (!it.empty()) {
        printPair(it.pop());
        if (!it.empty()) printString_(", ");
      }
      printString("");
    }
    i++;
  }
}

int main() {
  jlist<pair> l;
  int[][] a = new int[100][100];
  a[12][65] = 1;
  a[12][78] = 2;
  a[12][45] = 3;
  a[18][90] = 1;
  a[79][0] = 5;
  a[79][99] = 9;
  printSparseArray(sparseArray(a));
  return 0;
}
