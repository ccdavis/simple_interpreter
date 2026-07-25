let iterations := 0;
let not_escaped := true;
let max_iter := 5;

output "Starting loop (no function)";
for (not_escaped and (iterations < max_iter)) {
    output iterations;
    iterations := iterations + 1;
    if (iterations < 3) {
        not_escaped := true
    } else {
        not_escaped := false
    }
};
output "Final:";
output iterations