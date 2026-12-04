function solution(content: string) {
  return content
    .split("\n")
    .map((line) => line.matchAll(/\\|\"/g).toArray().length + 2)
    .reduce((acc, cur) => acc + cur, 0);
}

Deno.readTextFile("day08.dat")
  .then((content) => content.trim())
  .then(solution)
  .then(console.log);
