let not_escaped := true;
let iterations := 0;
let max_iter := 5;

output "Starting loop";
for (not_escaped and (iterations < max_iter)) {
    output "In loop, iteration:";
    output iterations;
    iterations := iterations + 1;
    if (iterations < 3) {
        not_escaped := true
    } else {
        not_escaped := false
    }
};
output "Final iterations:";
output iterations