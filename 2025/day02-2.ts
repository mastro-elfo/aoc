function solution(content: string) {
  return content
    .split(",")
    .map((range) => range.split("-").map(Number))
    .map(([start, end]) =>
      Array.from({ length: end - start + 1 }).reduce<number>(
        (acc, _, index) => acc + (isInvalid(start + index) ? start + index : 0),
        0,
      ),
    )
    .reduce((acc, cur) => acc + cur, 0);
}

function isInvalid(n: number, size = 2) {
  const asString = String(n);
  if (asString.length < size) return false;
  const chunk = asString.substring(0, asString.length / size);
  if (chunk.repeat(size) === asString) return true;
  return isInvalid(n, size + 1);
}

Deno.readTextFile("day02.dat")
  .then((content) => content.trim())
  .then(solution)
  .then(console.log);
