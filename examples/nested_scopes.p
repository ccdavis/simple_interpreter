let x := 10;
let y := 20;
output "Global x:";
output x;
output "Global y:";
output y;

if (x < y) {
    let x := 100;
    let z := 30;
    output "Inner scope x (shadowing):";
    output x;
    output "Inner scope z:";
    output z;
    output "Inner scope can still see y:";
    output y;
    
    if (z > 25) {
        let x := 1000;
        let w := 40;
        output "Deeply nested x:";
        output x;
        output "Deeply nested w:";
        output w;
        output "Can still see y from global:";
        output y;
        output "Can still see z from parent scope:";
        output z
    };
    
    output "Back to middle scope x:";
    output x
};

output "Back to global x:";
output x;
output "Global y still:";
output y;

for (x < 15) {
    let loop_var := x * 2;
    output "Loop iteration with loop_var:";
    output loop_var;
    x := x + 1
};

output "Final global x after loop:";
output x