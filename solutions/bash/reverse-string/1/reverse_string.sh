reverse_string() {
    local str="$1"
    local rev=""
    for (( i=${#str}-1; i>=0; i-- )); do
        rev="$rev${str:$i:1}"
    done
    echo "$rev"
}

#calls function 
reverse_string "$1"