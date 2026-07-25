let x := 10;
output "Initial x:";
output x;

if (true) {
    x := 50;
    output "Modified x in inner scope:";
    output x
};

output "x after inner scope modification:";
output x;

if (true) {
    let x := 100;
    x := 200;
    output "Shadowed x modified:";
    output x
};

output "Original x (should still be 50):";
output x