# A second Forth written for a slightly different SUBLEQ machine
## Written by Nathanaëlle Courant.

This was taken from <https://github.com/Ekdohibs/subleq>, referenced here:
<https://logs.guix.gnu.org/bootstrappable/2024-10-28.log>. License is unknown.

It takes a very different approach, and uses a slightly different SUBLEQ
machine. It is a very impressive work and seems to be made completely
independently. I have added it here because it is very interesting. It makes
a small, fast Forth, but lacks many of the features of the `howerj/subleq`
Forth, none of the words for input are yet implemented, nor are the bitwise
operators, you cannot program the Forth interactively at the moment, numeric
output is also missing and characters are stored one per cell (a trade-off,
not a disadvantage).

Ideally this would be ported so it works on the more conventional SUBLEQ
systems, however, it is a valid SUBLEQ system. This version of the SUBLEQ
interpreter might be more amenable to a hardware implementation (although there
is an implementation of the more traditional one in this repo, written in
VHDL).

To run:

	cc subleq.c -o subleq
	./subleq run.subleq

Or to run the (slower) original:

	python3 subleq.py run.subleq

