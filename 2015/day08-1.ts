function solution(content: string) {
  return content
    .split("\n")
    .map(
      (line) =>
        line.matchAll(/\\\\|\\\"/g).toArray().length +
        3 * line.matchAll(/\\x[0-9a-f]{2}/g).toArray().length,
    )
    .reduce((acc, cur) => acc + cur + 2, 0);
}

Deno.readTextFile("day08.dat")
  .then((content) => content.trim())
  .then(solution)
  .then(console.log);
