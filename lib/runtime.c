#include <stdio.h>

void printInt(int x) {
  printf("%d\n", x);
}

void printDouble(double d) {
  printf("%.1lf\n", d);
}

void printString(char* str) {
  printf("%s\n", str);
}

int readInt() {
  int r;
  scanf("%d", &r);
  return r;
}

double readDouble() {
  double r;
  scanf("%lf", &r);
  return r;
}
