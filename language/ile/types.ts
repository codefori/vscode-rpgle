
export interface IRange {
  start: number;
  end: number;
}

export interface IRangeWithLine extends IRange {
  line: number;
}

export interface Token {
  value?: string;
  block?: Token[];
  type: string;
  range: IRangeWithLine;
}

/** A token that always has a value, such as those read from fixed-format columns */
export type ValueToken = Token & { value: string };