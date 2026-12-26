/* Apollo GCC uses leading underscores for these C symbols. */
extern long Answer(void);
long External = 38;
int main(void) { return Answer() == (long)&External + 4 ? 0 : 1; }
