#!/usr/bin/env bash
set -euo pipefail

if (( $# > 1 )); then
    printf 'Usage: %s [path-to-executable]\n' "$0" >&2
    exit 2
fi

if (( $# == 1 )); then
    game=$1
    [[ $game = /* ]] || game=$PWD/$game
else
    cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."
    mkdir -p build/terminal
    game=$PWD/build/terminal/rpg-terminal
    ghc --make -Wall -isrc -hide-all-packages -package base \
        -outputdir build/terminal -main-is Game.runGame src/Game.hs -o "$game"
fi

if [[ ! -f $game || ! -x $game ]]; then
    printf 'Terminal executable is unavailable: %s\n' "$game" >&2
    exit 2
fi

name_prompt='Enter your character name.'
class_prompt='Choose a class (warrior, mage, rogue).'
action_prompt='Choose an action (attack, defend, cast spell, drink potion).'
end_of_input='End of input. Exiting.'

check_session() {
    local label=$1 input=$2 expected=$3 actual status
    if actual=$(printf '%s' "$input" | timeout --kill-after=1s 5s "$game" 2>&1); then
        if [[ $actual == "$expected" ]]; then
            printf 'PASS: %s\n' "$label"
            return
        fi
        printf 'FAIL: %s (unexpected transcript)\n' "$label" >&2
        diff -u <(printf '%s\n' "$expected") <(printf '%s\n' "$actual") >&2
        exit 1
    else
        status=$?
        printf 'FAIL: %s (process exited %d)\n%s\n' "$label" "$status" "$actual" >&2
        exit 1
    fi
}

expected_warrior_state() {
    printf 'Player %s (Warrior) | HP %s/30 | Potions 2 | Defending no | Mana 0\n' "$1" "$2"
    printf 'Enemy Goblin | HP %s/30 | Potions %s | Defending no\n' "$3" "$4"
}

expected_mage_state() {
    local player_hp=$1 enemy_hp=$2 player_potions=${3:-2} mana=${4:-12} enemy_potions=${5:-1}
    printf 'Player Ada (Mage) | HP %s/22 | Potions %s | Defending no | Mana %s\n' \
        "$player_hp" "$player_potions" "$mana"
    printf 'Enemy Goblin | HP %s/30 | Potions %s | Defending no\n' "$enemy_hp" "$enemy_potions"
}

expected_warrior_attack() {
    printf '%s\n' "$action_prompt" 'Ada attacks Goblin for 6 damage.'
}

expected_warrior_victory() {
    printf '%s\n' "$name_prompt" "$class_prompt"
    expected_warrior_state Ada 30 30 1
    expected_warrior_attack
    printf '%s\n' 'Goblin attacks Ada for 4 damage.'
    expected_warrior_state Ada 26 24 1
    expected_warrior_attack
    printf '%s\n' 'Goblin attacks Ada for 4 damage.'
    expected_warrior_state Ada 22 18 1
    expected_warrior_attack
    printf '%s\n' 'Goblin attacks Ada for 4 damage.'
    expected_warrior_state Ada 18 12 1
    expected_warrior_attack
    printf '%s\n' 'Goblin drinks a potion and restores 10 HP.'
    expected_warrior_state Ada 18 16 0
    expected_warrior_attack
    printf '%s\n' 'Goblin attacks Ada for 4 damage.'
    expected_warrior_state Ada 14 10 0
    expected_warrior_attack
    printf '%s\n' 'Goblin attacks Ada for 4 damage.'
    expected_warrior_state Ada 10 4 0
    expected_warrior_attack
    expected_warrior_state Ada 10 0 0
    printf '%s\n' 'Victory!'
}

expected_mage_round() {
    printf '%s\n' "$action_prompt" \
        'Ada attacks Goblin for 4 damage.' 'Goblin attacks Ada for 6 damage.'
    expected_mage_state "$1" "$2"
}

expected_mage_defeat() {
    printf '%s\n' "$name_prompt" "$class_prompt"
    expected_mage_state 22 30
    expected_mage_round 16 26
    expected_mage_round 10 22
    expected_mage_round 4 18
    expected_mage_round 0 14
    printf '%s\n' 'Defeat.'
}

expected_rogue_state() {
    printf 'Player Ada (Rogue) | HP %s/24 | Potions 2 | Defending no | Mana 0\n' "$1"
    printf 'Enemy Goblin | HP %s/30 | Potions %s | Defending no\n' "$2" "$3"
}

expected_rogue_victory() {
    local attack='Ada attacks Goblin for 7 damage.'
    local enemy_attack='Goblin attacks Ada for 5 damage.'

    printf '%s\n' "$name_prompt" "$class_prompt"
    expected_rogue_state 24 30 1
    printf '%s\n' "$action_prompt" 'Ada defends.' 'Goblin attacks Ada for 2 damage.'
    expected_rogue_state 22 30 1
    printf '%s\n' "$action_prompt" "$attack" "$enemy_attack"
    expected_rogue_state 17 23 1
    printf '%s\n' "$action_prompt" "$attack" "$enemy_attack"
    expected_rogue_state 12 16 1
    printf '%s\n' "$action_prompt" "$attack" 'Goblin drinks a potion and restores 10 HP.'
    expected_rogue_state 12 19 0
    printf '%s\n' "$action_prompt" "$attack" "$enemy_attack"
    expected_rogue_state 7 12 0
    printf '%s\n' "$action_prompt" "$attack" "$enemy_attack"
    expected_rogue_state 2 5 0
    printf '%s\n' "$action_prompt" "$attack"
    expected_rogue_state 2 0 0
    printf '%s\n' 'Victory!'
}

expected_mage_victory() {
    local spell='Ada casts a spell on Goblin for 10 damage.'
    local attack='Ada attacks Goblin for 4 damage.'
    local enemy_attack='Goblin attacks Ada for 6 damage.'

    printf '%s\n' "$name_prompt" "$class_prompt"
    expected_mage_state 22 30
    printf '%s\n' "$action_prompt" "$spell" "$enemy_attack"
    expected_mage_state 16 20 2 8 1
    printf '%s\n' "$action_prompt" "$spell" 'Goblin drinks a potion and restores 10 HP.'
    expected_mage_state 16 20 2 4 0
    printf '%s\n' "$action_prompt" 'Ada drinks a potion and restores 6 HP.' "$enemy_attack"
    expected_mage_state 16 20 1 4 0
    printf '%s\n' "$action_prompt" "$spell" "$enemy_attack"
    expected_mage_state 10 10 1 0 0
    printf '%s\n' "$action_prompt" 'Not enough mana to cast a spell.'
    printf '%s\n' "$action_prompt" "$attack" "$enemy_attack"
    expected_mage_state 4 6 1 0 0
    printf '%s\n' "$action_prompt" 'Ada drinks a potion and restores 10 HP.' "$enemy_attack"
    expected_mage_state 8 6 0 0 0
    printf '%s\n' "$action_prompt" 'No potions remaining.'
    printf '%s\n' "$action_prompt" "$attack" "$enemy_attack"
    expected_mage_state 2 2 0 0 0
    printf '%s\n' "$action_prompt" "$attack"
    expected_mage_state 2 0 0 0 0
    printf '%s\n' 'Victory!'
}

expected_retries() {
    local name_error='Enter a name with at least one non-whitespace character.'
    local action_error='Invalid action. Enter one of the listed commands.'
    printf '%s\n' "$name_prompt" "$name_error" "$name_prompt" "$name_error" "$name_prompt"
    printf '%s\n' "$class_prompt" 'Invalid class. Choose warrior, mage or rogue.' "$class_prompt"
    expected_warrior_state 'Ada Stone' 30 30 1
    printf '%s\n' "$action_prompt" "$action_error" "$action_prompt" \
        'Only a Mage can cast a spell.' "$action_prompt" \
        'HP is already at maximum.' "$action_prompt" \
        'Ada Stone attacks Goblin for 6 damage.' 'Goblin attacks Ada Stone for 4 damage.'
    expected_warrior_state 'Ada Stone' 26 24 1
    printf '%s\n' "$action_prompt" "$action_error" "$action_prompt" "$end_of_input"
}

prompt_pid=

cleanup_prompt_test() {
    if [[ -n $prompt_pid ]]; then
        kill "$prompt_pid" 2>/dev/null || true
        wait "$prompt_pid" 2>/dev/null || true
    fi
}

expect_line() {
    local fd=$1 expected=$2 actual=
    if ! IFS= read -r -t 2 -u "$fd" actual || [[ $actual != "$expected" ]]; then
        printf 'FAIL: prompt visibility (expected %q, got %q)\n' "$expected" "$actual" >&2
        exit 1
    fi
}

check_prompt_visibility() {
    local input_fd output_fd status=0
    coproc PROMPT_GAME { exec timeout --kill-after=1s 5s "$game"; }
    prompt_pid=$PROMPT_GAME_PID
    input_fd=${PROMPT_GAME[1]}
    # Keep a reader open even if Bash closes the coprocess descriptors on exit.
    exec {output_fd}<&"${PROMPT_GAME[0]}"

    expect_line "$output_fd" "$name_prompt"
    printf '%s\n' 'Ada' >&"$input_fd"
    expect_line "$output_fd" "$class_prompt"
    printf '%s\n' 'warrior' >&"$input_fd"
    expect_line "$output_fd" 'Player Ada (Warrior) | HP 30/30 | Potions 2 | Defending no | Mana 0'
    expect_line "$output_fd" 'Enemy Goblin | HP 30/30 | Potions 1 | Defending no'
    expect_line "$output_fd" "$action_prompt"

    exec {input_fd}>&-
    expect_line "$output_fd" "$end_of_input"
    wait "$prompt_pid" || status=$?
    prompt_pid=
    exec {output_fd}<&-
    if (( status != 0 )); then
        printf 'FAIL: prompt visibility (process exited %d)\n' "$status" >&2
        exit 1
    fi
    printf '%s\n' 'PASS: prompts visible before input'
}

trap cleanup_prompt_test EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
trap 'exit 141' PIPE

# Supply one extra command in each encounter to catch prompts after the outcome.
check_session 'Warrior victory' \
    $'Ada\nwarrior\nattack\nattack\nattack\nattack\nattack\nattack\nattack\nattack\n' \
    "$(expected_warrior_victory)"
check_session 'Mage defeat' $'Ada\nmage\nattack\nattack\nattack\nattack\nattack\n' \
    "$(expected_mage_defeat)"
check_session 'invalid input and illegal actions preserve the battle' \
    $'\n \t \nAda Stone\ncleric\n WaRrIoR \nheal\ncast spell\ndrink potion\nattack\n1\n' \
    "$(expected_retries)"
check_session 'EOF at name selection' '' "$(printf '%s\n' "$name_prompt" "$end_of_input")"
check_session 'EOF at class selection' $'Ada\n' \
    "$(printf '%s\n' "$name_prompt" "$class_prompt" "$end_of_input")"
check_session 'EOF during combat' $'Ada\nwarrior\n' \
    "$(printf '%s\n' "$name_prompt" "$class_prompt"
        expected_warrior_state Ada 30 30 1
        printf '%s\n' "$action_prompt" "$end_of_input")"
check_prompt_visibility
check_session 'Rogue victory with defense' \
    $'Ada\nrogue\ndefend\nattack\nattack\nattack\nattack\nattack\nattack\nattack\n' \
    "$(expected_rogue_victory)"
check_session 'Mage victory after mana and potion exhaustion' \
    $'Ada\nmage\ncast spell\ncast spell\ndrink potion\ncast spell\ncast spell\nattack\ndrink potion\ndrink potion\nattack\nattack\nattack\n' \
    "$(expected_mage_victory)"
printf '%s\n' 'All 9 terminal checks passed.'
