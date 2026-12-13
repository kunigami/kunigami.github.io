import mermaid from 'https://cdn.jsdelivr.net/npm/mermaid@12.4.1/dist/mermaid.esm.min.mjs';

mermaid.initialize({
  startOnLoad: false,
  securityLevel: 'strict',
  theme: 'base',
  themeVariables: {
    fontSize: '14px',
    primaryColor: '#8FA8E8',
    primaryTextColor: '#172033',
    edgeLabelBackground: '#ffffff',
  },
  fontFamily: '"Open Sans", Verdana, sans-serif',
  flowchart: {
    htmlLabels: false,
    padding: 8,
    minNodeWidth: 0,
  },
});

// Wait for the blog's fonts before Mermaid measures diagram labels.
await document.fonts.ready;

const sources = document.querySelectorAll('pre > code.language-mermaid, pre.mermaid');
for (const [index, source] of Array.from(sources).entries()) {
  const block = source.tagName === 'CODE' ? source.parentElement : source;

  try {
    // Validate before rendering so invalid diagrams keep their original source.
    await mermaid.parse(source.textContent);
    const { svg, bindFunctions } = await mermaid.render(`mermaid-diagram-${index}`, source.textContent);
    const diagram = document.createElement('div');
    diagram.className = 'mermaid-diagram';
    diagram.innerHTML = svg;
    block.replaceWith(diagram);
    bindFunctions?.(diagram);
  } catch (error) {
    console.error('Could not render Mermaid diagram:', error);
  }
}
