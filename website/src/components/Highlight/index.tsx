import React from 'react';

export type HighlightPart = { start: number; end: number; className: string | undefined };

/** Shows the source of a pattern with its parts, which are in order and do not overlap, in their classes. */
const Highlight: React.FC<{ source: string; flags?: string; parts: readonly HighlightPart[] }> = ({
  source,
  flags = '',
  parts,
}) => {
  const spans = [];
  let index = 0;
  for (const { start, end, className } of parts) {
    if (index < start) {
      spans.push(<span key={index}>{source.substring(index, start)}</span>);
    }
    spans.push(
      <span key={start} className={className}>
        {source.substring(start, end)}
      </span>,
    );
    index = end;
  }
  if (index < source.length) {
    spans.push(<span key={index}>{source.substring(index)}</span>);
  }
  return (
    <pre>
      <code>
        /{spans}/{flags}
      </code>
    </pre>
  );
};

export default Highlight;
