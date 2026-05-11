declare module 'potrace' {
  export interface PotraceOptions {
    turnPolicy?: 'black' | 'white' | 'left' | 'right' | 'minority' | 'majority';
    turdSize?: number;
    alphaMax?: number;
    optCurve?: boolean;
    optTolerance?: number;
    threshold?: number;
    blackOnWhite?: boolean;
    color?: string;
    background?: string;
    width?: number;
    height?: number;
  }

  export type TraceCallback = (
    err: Error | null,
    svg: string,
    instance: unknown,
  ) => void;

  export function trace(
    file: string | Buffer,
    options: PotraceOptions,
    callback: TraceCallback,
  ): void;
  export function trace(file: string | Buffer, callback: TraceCallback): void;

  export function posterize(
    file: string | Buffer,
    options: PotraceOptions & { steps?: number | number[]; fillStrategy?: string },
    callback: TraceCallback,
  ): void;
}
