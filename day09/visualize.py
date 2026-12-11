from sys import stdin, stdout

tr = str.maketrans("#.|-F7JL", "\u25A0·\u2502\u2500\u250C\u2510\u2518\u2514")
stdout.write(stdin.read().translate(tr))
