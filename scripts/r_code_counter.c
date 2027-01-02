/* A trial: .COUNT(17) adds one to the 18th number of the file /w/counts/now. scripts/r_code.R puts this into the C code of
   an old R, before its table of functions, so that it is there before R reads any of its own R code. The file is mapped
   into memory and shared, so a crash loses nothing, and processes that R starts or forks count into it too. Without the
   file nothing is counted. */
/* unistd.h has it, but also a syscall, which R 0.49 declares in its own way. */
extern int close(int);
static unsigned long *count_at = 0;
static long count_n = -1;

static void count_open(void)
{
    int fd = open("/w/counts/now", O_RDWR);
    struct stat file;
    off_t size;
    void *at;

    count_n = 0;
    if (fd < 0) return;
    size = fstat(fd, &file) == 0 ? file.st_size : 0;
    if (size > 0) {
	at = mmap(0, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
	if (at != MAP_FAILED) {
	    count_at = (unsigned long *) at;
	    count_n = size / sizeof(unsigned long);
	}
    }
    close(fd);
}

SEXP do_COUNT(SEXP call, SEXP op, SEXP args, SEXP rho)
{
    SEXP number = CAR(args);
    long i = -1;

    if (count_n < 0) count_open();
    if (TYPEOF(number) == REALSXP) i = (long) REAL(number)[0];
    if (i >= 0 && i < count_n) count_at[i]++;
    return R_NilValue;
}

