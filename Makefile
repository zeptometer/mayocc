CFLAGS=-std=c11 -g -static

mayocc: mayocc.c

test: mayocc
        ./test.sh

clean:
        rm -f mayocc *.o *~ tmp*

.PHONY: test clean
