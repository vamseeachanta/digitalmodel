// Quarter vessel in developed coordinates x, u, w. The driver wraps the
// surface around x and keeps the bore straight along z. All dimensions in mm.
DefineConstant[ a = 500, t = 10, b = 40, tn = 10, projection = 100,
                L = 1200, n = 2, splits = 0 ];
strips = n + splits; // Extra strips graded towards the corner in the driver.
s = 2*(b+tn+t);
Point(1) = {0,0,0};
r[] = {b, b+tn, b+tn+t};
For i In {0:2}
  j = 10*(i+1);
  Point(j) = {r[i],0,0};
  Point(j+1) = {r[i]/Sqrt(2),r[i]/Sqrt(2),0};
  Point(j+2) = {0,r[i],0};
  Circle(j) = {j,1,j+1};
  Circle(j+1) = {j+1,1,j+2};
EndFor
Point(40) = {s,0,0}; Point(41) = {s,s,0}; Point(42) = {0,s,0};
Line(40) = {40,41}; Line(41) = {41,42};
For i In {1:3}
  j = 10*i;
  For k In {0:2}
    Line(j+2+k) = {j+k,j+k+10};
  EndFor
  For k In {0:1}
    Curve Loop(j+k) = {j+2+k,j+10+k,-(j+3+k),-(j+k)};
    Plane Surface(j+k) = {j+k};
  EndFor
EndFor
Point(50) = {L,0,0}; Point(51) = {L,s,0};
Point(52) = {L,Pi*a,0}; Point(53) = {s,Pi*a,0}; Point(54) = {0,Pi*a,0};
Line(50) = {40,50}; Line(51) = {50,51}; Line(52) = {41,51};
Line(53) = {51,52}; Line(54) = {53,52}; Line(55) = {41,53};
Line(56) = {42,54}; Line(57) = {54,53};
Curve Loop(40) = {50,51,-52,-40}; Plane Surface(40) = {40};
Curve Loop(41) = {52,53,-54,-55}; Plane Surface(41) = {41};
Curve Loop(42) = {-41,55,-57,-56}; Plane Surface(42) = {42};

Transfinite Curve {10,11,20,21,30,31,40,41,51,57} = 2*n+1;
Transfinite Curve {12:14,22:24} = strips+1;
Transfinite Curve {32:34} = 3*n+1 Using Progression 2^(1/n);
Transfinite Curve {50,52,54} = 7*n+1 Using Progression 1.45^(1/n);
Transfinite Curve {53,55,56} = 10*n+1 Using Progression 1.18^(1/n);
Transfinite Surface "*";
Recombine Surface "*";
wall[] = Extrude {0,0,t} {
  Surface{10,11,20,21,30,31,40,41,42}; Layers{strips}; Recombine;
};
// Each extrusion returns the roof, the volume, then four sides.
neck[] = Extrude {0,0,projection} {
  Surface{wall[0],wall[6]}; Layers{{strips,3*n},{0.1,1}}; Recombine;
};
Physical Volume(1) = Volume{:};
Mesh.ElementOrder = 2;
Mesh.SecondOrderIncomplete = 1;
