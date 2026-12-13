for f in ./R/*; do
  base=$(basename "$f")
  dir=$(dirname "$f")
  newname="$(echo "${base:0:1}" | tr '[:lower:]' '[:upper:]')${base:1}"
  [ "$base" != "$newname" ] && mv "$f" "$dir/$newname"
done
