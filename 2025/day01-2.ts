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

  if (amount === 0) {
    return state;
  }

  if (direction === "L" && current === 0) {
    return rotate(
      {
        current: 99,
        counter,
      },
      { direction: "L", amount: amount - 1 },
    );
  }
  if (direction === "L" && current - amount > 0) {
    return { current: current - amount, counter };
  }
  if (direction === "L") {
    return rotate(
      {
        current: 0,
        counter: counter + 1,
      },
      { direction: "L", amount: amount - current },
    );
  }
  if (direction === "R" && current === 99) {
    return rotate(
      {
        current: 0,
        counter: counter + 1,
      },
      { direction: "R", amount: amount - 1 },
    );
  }
  if (direction === "R" && current + amount < 99) {
    return { current: current + amount, counter };
  }
  if (direction === "R") {
    return rotate(
      {
        current: 99,
        counter: counter,
      },
      { direction: "R", amount: amount - 99 + current },
    );
  }

  throw new Error("Invalid state or instruction");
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
