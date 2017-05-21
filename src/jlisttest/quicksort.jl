void printIntList(List<int> l) {
  List<int> it = l.iterator();
  printString_("[");
  while (!it.empty()) {
    printInt_(it.pop());
    if (!it.empty()) printString_(", ");
  }
  printString("]");
}

List:<int> qsort(List<int> nums) {
  if (nums.length() > 1) {
    int piv = nums.pop();
    List<int> small, big;
    small = [ int : x | int x <- nums, if x < piv ] ;
    big = [ int : x | int x <- nums, if x >= piv ] ;
    small = qsort(small);
    big = qsort(big);
    big.cons(piv);
    small.concat(big);
    return small;
  }
  return nums;
}

int main() {
  List<int> nums = <int>[4,4,5,0,32,8,6,3,54] ;
  printIntList(nums);
  nums = qsort(nums);
  printIntList(nums);
  return 0;
}
