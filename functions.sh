function :e() {
	vim "$HOME/codez/dotfiles/local.zsh"
	echo "sourcing envvars..."
	. "$HOME/codez/dotfiles/local.zsh"
	echo "done."
	cd $DEFAULT_DIR
}

function delete-old-branches() {
	git branch --merged origin/main | grep -v 'main$' | xargs git branch -D
}

function enum-headers() {
	local input="${1:-/dev/stdin}"
	head -1 "$input" | tr , '\n' | nl
}

function table() {
	column -s, -t "$1"
}

function get-pr-summaries() {
	gh pr list --state merged --author @me --json url --limit 10000
}
