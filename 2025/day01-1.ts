type State = {
  current: number;
  counter: number;
};

type Instruction = {
  direction: "L" | "R";
  amount: number;
};

function solution(content: string) {
  return content
    .split("\n")
    .map(parse)
    .reduce<State>(rotate, { current: 50, counter: 0 }).counter;
}

function rotate(state: State, instruction: Instruction): State {
  const { direction, amount } = instruction;
  const { current, counter } = state;
  const newPos = norm(current + (direction === "L" ? -amount : amount));
  return { current: newPos, counter: counter + (newPos === 0 ? 1 : 0) };
}

function norm(n: number) {
  if (n > 99) {
    return n % 100;
  }
  while (n < 0) {
    n += 100;
  }
  return n;
}

function parse(line: string): Instruction {
  if (line.startsWith("L"))
    return {
      direction: "L",
      amount: Number(line.slice(1)),
    };
  return {
    direction: "R",
    amount: Number(line.slice(1)),
  };
}

Deno.readTextFile("day01.dat")
  .then((content) => content.trim())
  .then(solution)
  .then(console.log);
