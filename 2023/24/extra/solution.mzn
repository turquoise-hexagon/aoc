int: N;

% bound the search
int: T_LIM = 10000000000000;
int: C_LIM = 1000000000000000;
int: V_LIM = 300;

array [1..N, 1..3] of int: COORDS;
array [1..N, 1..3] of int: VELOCITIES;

array [1..N] of var      0..T_LIM: times;
array [1..3] of var -C_LIM..C_LIM: coords;
array [1..3] of var -V_LIM..V_LIM: velocities;

constraint
    forall(i in 1..N, j in 1..3) (
        COORDS[i, j] + VELOCITIES[i, j] * times[i] == coords[j] + velocities[j] * times[i]
    );

output [show(sum(coords))]
