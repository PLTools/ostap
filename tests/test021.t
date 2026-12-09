  $ ./test021.exe
  a+b+c, all, ascending:
   Error at (1:1): 
      a at (1:1) 
   Error at (1:3): 
      c at (1:3) 
      b at (1:3)-(1:5) 
  a+b+c, first 2, descending:
   Error at (1:3): 
      c at (1:3) 
      b at (1:3)-(1:5) 
   Error at (1:1): 
      a at (1:1) 
  a+b+c, first 1, descending:
   Error at (1:3): 
      c at (1:3) 
      b at (1:3)-(1:5) 
  c+(a+b), all, ascending:
   Error at (1:1): 
      a at (1:1) 
   Error at (1:3)-(1:5): 
      b at (1:3)-(1:5) 
      c at (1:3) 
  c+(a+b), first 2, descending:
   Error at (1:3)-(1:5): 
      b at (1:3)-(1:5) 
      c at (1:3) 
   Error at (1:1): 
      a at (1:1) 
  c+(a+b), first 1, descending:
   Error at (1:3)-(1:5): 
      b at (1:3)-(1:5) 
      c at (1:3) 
  comments, all, ascending:
   Error at (1:1): in abc
      a at (1:1) 
      c at (1:3) 
      b at (1:3)-(1:5) 
   Error at (2:1): 
      e at (2:1) in d
      d at (2:1) 
  comments, first 2, descending:
   Error at (2:1): 
      e at (2:1) in d
      d at (2:1) 
   Error at (1:1): in abc
      c at (1:3) 
      b at (1:3)-(1:5) 
      a at (1:1) 
  comments, first 1, descending:
   Error at (2:1): 
      e at (2:1) in d
      d at (2:1) 
  twice, all, ascending:
   Error at (1:1): 
      a at (1:1) 
   Error at (1:3): 
      c at (1:3) 
      b at (1:3)-(1:5) 
  twice, first 2, descending:
   Error at (1:3): 
      c at (1:3) 
      b at (1:3)-(1:5) 
   Error at (1:1): 
      a at (1:1) 
  twice, first 1, descending:
   Error at (1:3): 
      c at (1:3) 
      b at (1:3)-(1:5) 
  retrieved twice: same
  chains:
    (7:1): 28571 items, the first is m199996 at (7:1)
    (7:1): 28571 items, the first is m6 at (7:1)
  nested comments:
    (1:1): 2 items, the first is x at (1:1)
