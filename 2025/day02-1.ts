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

function isInvalid(n: number) {
  const asString = String(n);
  const left = asString.substring(0, asString.length / 2);
  const right = asString.substring(asString.length / 2);
  return left === right;
}

Deno.readTextFile("day02.dat")
  .then((content) => content.trim())
  .then(solution)
  .then(console.log);
