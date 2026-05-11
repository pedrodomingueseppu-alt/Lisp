export interface Point {
  x: number;
  y: number;
}

export interface Polyline {
  points: Point[];
  closed: boolean;
  layer?: string;
}

export interface DxfWriteOptions {
  defaultLayer?: string;
}

export function writeDxf(polylines: Polyline[], options: DxfWriteOptions = {}): string {
  const defaultLayer = options.defaultLayer ?? '0';
  const layers = new Set<string>([defaultLayer]);
  for (const pl of polylines) {
    if (pl.layer) layers.add(pl.layer);
  }

  const out: string[] = [];
  const tag = (code: number, value: string | number): void => {
    out.push(code.toString());
    out.push(typeof value === 'number' ? formatGroupValue(code, value) : value);
  };

  tag(0, 'SECTION');
  tag(2, 'HEADER');
  tag(9, '$ACADVER');
  tag(1, 'AC1015');
  tag(9, '$INSUNITS');
  tag(70, 4);
  tag(0, 'ENDSEC');

  tag(0, 'SECTION');
  tag(2, 'TABLES');
  tag(0, 'TABLE');
  tag(2, 'LAYER');
  tag(70, layers.size);
  for (const name of layers) {
    tag(0, 'LAYER');
    tag(2, name);
    tag(70, 0);
    tag(62, 7);
    tag(6, 'CONTINUOUS');
  }
  tag(0, 'ENDTAB');
  tag(0, 'ENDSEC');

  tag(0, 'SECTION');
  tag(2, 'ENTITIES');
  for (const pl of polylines) {
    if (pl.points.length < 2) continue;
    tag(0, 'LWPOLYLINE');
    tag(8, pl.layer ?? defaultLayer);
    tag(100, 'AcDbEntity');
    tag(100, 'AcDbPolyline');
    tag(90, pl.points.length);
    tag(70, pl.closed ? 1 : 0);
    for (const p of pl.points) {
      tag(10, p.x);
      tag(20, p.y);
    }
  }
  tag(0, 'ENDSEC');

  tag(0, 'EOF');
  return out.join('\n') + '\n';
}

function formatGroupValue(code: number, value: number): string {
  if (!Number.isFinite(value)) throw new Error(`Valor inválido para group code ${code}: ${value}`);
  if (isIntegerCode(code)) return Math.trunc(value).toString();
  return Math.abs(value) < 1e-10 ? '0.0' : value.toFixed(6);
}

function isIntegerCode(code: number): boolean {
  return (
    (code >= 60 && code <= 79) ||
    (code >= 90 && code <= 99) ||
    (code >= 170 && code <= 179) ||
    (code >= 270 && code <= 289) ||
    (code >= 370 && code <= 389) ||
    (code >= 400 && code <= 409) ||
    (code >= 1060 && code <= 1071)
  );
}
