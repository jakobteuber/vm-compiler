int errno;

int factorial(int k) {
  if (k <= 0) {
    return 1;
  }
  return k * factorial(k - 1);
}

int main() { return factorial(5); }