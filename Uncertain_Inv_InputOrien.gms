SET
      J      "Hospital No."  / 1 * 30/
      O      Output No.      / O1 , O2/
      I      Input No.       / I1 * I5/ ;

ALIAS(J,M);
ALIAS(O,OO);
ALIAS(I,II);

PARAMETER
XX1(I),YY1(O),XX2(I),YY2(O),E1,E2,del,al(I),be(O),del2(O);


*The avrage of the uncertaine inputs has been considered.
*        Beds      Phys     Nurs    Death(mean value) Confirmed cases(mean value)
TABLE X1(J,I)
          I1        I2          I3          I4          I5
1        3.4        3.1        5.7         17.0       1420.4
2        1.7        0.8        2.3         2.3        1470.0
3        5.5        3.2        20.1        63.7       4205.9
4        2.4        2.3        5.7         1260.1     49498.7
5        2.6        4.4        10.6        8.2        1053.4
6        2.8        3.6        19.3        3.8        236.3
7        6          3.3        10.3        418.3      16966.1
8        7.8        4.5        12.3        209.8      11021.2
9        1.9        1.5        2           358.5      7944.4
10       1.2        0.9        2.3         83.3       3863.3
11       2.9        3.5        18.4        14.5       589.0
12       3.2        4          6.6         480.8      13609.0
13       12.7       2.6        12.4        22.4       1499.3
14       2          2.2        3.4         3.0        721.9
15       2.9        3.8        11.3        64.0       5206.1
16       2.5        3.4        11.2        0.2        14.1
17       3.4        5.1        18.6        2.8        320.0
18       1.2        2          4.4         9.8        841.3
19       6.1        3.7        6.8         183.1      8371.0
20       3.5        5.6        7.6         44.6       2652.6
21       1.1        2.5        7.2         1.6        937.2
22       7.1        3          7.4         101.7      4095.7
23       7.1        3.8        6.2         362.9      20225.8
24       2.2        2.6        5.5         40.4       2358.6
25       12.7       2.5        8.5         5.5        372.2
26       3          4.6        6.3         331.3      12464.6
27       4.5        4.4        18.7        50.9       2926.0
28       3          2          3.4         134.8      14335.2
29       1.9        2.9        6.4         4.3        1323.4
30       2.7        3.6        12.5        2262.7     129683.3  ;

*The avrage of the uncertaine outputs has been considered.
*           GDP         Recovery (mean value)
TABLE Y1(J,O)
             O1        O2
1         1167.2        232
2         339.5        1057
3         603.0        4549
4         39492.4      869
5         798.6        5925
6         188.6        4318
7         1140.5       4430
8         8745.1       5260
9         6350.5       271
10        3474.2       215
11        2885.3       5617
12        9406.1       2798
13        1400.4       3805
14        568.0        417
15        33.9         5129
16        13.5         3857
17        204.6        8432
18        792.3        940
19        6660.8       956
20        2148.8       2065
21        920.5        2418
22        3596.3       682
23        16200.2      739
24        2288.2       1205
25        274.5        2634
26        4911.9       2635
27        2063.7       9876
28        20650.5      543
29        1168.6       2313
30        121490.8     10732  ;


FREE VARIABLE
TETA1,TETA2,beta,tet;

POSITIVE VARIABLE
eta,lamb(j);

FILE  EFCCR/EF1/;

EQUATIONs
      OBJECT1
      CON1
      CON2,CON3
      OBJECT2
      CON4
      CON5,CON6;

OBJECT1..     TETA1=E=tet;
CON1(I)..     sum(j,lamb(j)*X1(j,i)) =L= tet*XX1(I) ;
CON2(O)..     sum(j,lamb(j)*Y1(j,o)) =G=  YY1(O) ;
CON3..        sum(j,lamb(j)) =E=1;


OBJECT2..     TETA2=E=sum(I,eta*(XX1(I)));
CON4(I)..     sum(j,lamb(j)*X1(j,i)) =L= tet.L*(1+eta)*XX1(I) ;
CON5(O)..     sum(j,lamb(j)*Y1(j,o)) =G=  (del+1)*YY1(O) ;
CON6..        sum(j,lamb(j)) =E=1;

* del=0.05;
del=0.1;

MODEL tt1     /OBJECT1,CON1,CON2,CON3/;
MODEL tt2     /OBJECT2,CON4,CON5,CON6/;


PUT EFCCR;

put '          Overal  al1           al2      al3      al4            al5     be1           be2      ' ;  put/;
Loop(M,
      Loop(O, YY1(O) = Y1(M,O));
      Loop(I, XX1(I) = X1(M,I));


 SOLVE tt1 USING LP MINIMIZING TETA1;

 SOLVE tt2 USING LP MINIMIZING TETA2;

PUT   M.TL:3:0 ,TETA1.L:10:4;
put ' eta='eta.L:8:4, ' ';
loop(I,  al(I)=(1+eta.L)*XX1(I));
  loop(I,  put al(I):10:1, '  ');

*   loop(O, del2(O)=del.L);
  Loop(O, be(O)=(1+del)*YY1(O));
 loop(O, put be(O):10:1, '  ');



  put/;
);
