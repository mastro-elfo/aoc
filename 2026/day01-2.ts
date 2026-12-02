function solution(content: string) {
  return Object.entries(
    content.split("\n").reduce<Record<string, number>>(
      (acc, cur) => ({
        ...acc,
        [cur.trim()]: (acc[cur.trim()] ?? 0) + 1,
      }),
      {},
    ),
  )
    .sort(([_a, a], [_b, b]) => a - b)
    .slice(0, 3)
    .reduce((acc, [cur]) => acc * Number(cur), 1);
}

Deno.readTextFile("day01.dat")
  .then((content) => content.trim())
  .then(solution)
  .then(console.log);
