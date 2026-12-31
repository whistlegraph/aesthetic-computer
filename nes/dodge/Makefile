dodge.nes: crt0.o main.o nes.cfg chr.bin
	ld65 -C nes.cfg -o $@ crt0.o main.o /opt/homebrew/share/cc65/lib/nes.lib
chr.bin: chr.py
	python3 chr.py
crt0.o: crt0.s chr.bin
	ca65 crt0.s -o $@
main.o: main.c
	cc65 -Oi -t nes main.c -o main.s && ca65 -t nes main.s -o $@
clean:
	rm -f *.o main.s dodge.nes chr.bin
