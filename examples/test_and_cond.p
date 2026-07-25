let a := true;
let b := 0;

output "Testing and condition:";
for (a and (b < 3)) {
    output b;
    b := b + 1
};
output "Done"