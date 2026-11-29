/*
 * Self-contained career-network renderer used by both CV variants.
 *
 * R/network.R writes the node, edge, and color data into the page and inlines
 * this file after the vendored D3 library. Paged.js calls plot_network() after
 * pagination so the force layout uses the final sidebar dimensions. Sequence
 * edges are solid; shared-year overlap edges are dashed.
 */

const data_json = document.querySelector("#data_for_network").textContent;
const {edges, nodes, colors} = JSON.parse(data_json);

class MyHandler extends Paged.Handler {
  constructor(chunker, polisher, caller) {
    super(chunker, polisher, caller);
  }

  afterRendered() {
    plot_network();
  }
}
Paged.registerHandlers(MyHandler);

function plot_network() {
  const networkElement = document.querySelector("svg#cv_network_viz");
  if (!networkElement || networkElement.dataset.rendered === "true") return;
  networkElement.dataset.rendered = "true";

  const {width, height} = networkElement.getBoundingClientRect();
  const svg = d3.select(networkElement)
    .attr("width", width)
    .attr("height", height);

  const color_scale = d3.scaleOrdinal()
    .domain(Object.keys(colors))
    .range(Object.values(colors));

  const simulation = d3.forceSimulation(nodes)
    .force("link", d3.forceLink(edges).id(d => d.id).distance(30).strength(0.55))
    .force("charge", d3.forceManyBody().strength(-55))
    .force("collision", d3.forceCollide().radius(8))
    .force("center", d3.forceCenter(width / 2, height / 2))
    .on("tick", ticked)
    .stop();

  const g = svg.append("g");

  const link = g
    .selectAll("line")
    .data(edges)
    .enter().append("line")
      .attr("stroke", d => d.edge_type === "sequence"
        ? "#3f596b"
        : "#93a6b2")
      .attr("stroke-dasharray", d => d.edge_type === "overlap" ? "2.5,2" : null)
      .attr("stroke-opacity", d => d.edge_type === "sequence" ? 0.88 : 0.52)
      .attr("stroke-width", d => d.edge_type === "sequence"
        ? 1.15
        : 0.45 + Math.min(d.overlap_years, 5) * 0.14);

  const node = g
    .attr("stroke", "#fff")
    .attr("stroke-width", 1.5)
    .selectAll("circle")
    .data(nodes)
    .enter().append("circle")
      .attr("r", 6)
      .attr("fill", d => color_scale(d.section))
      .call(drag(simulation));

  node.append("title")
    .text(d => `${d.section}\n${d.title}`);

  svg.call(d3.zoom()
    .extent([[0, 0], [width, height]])
    .scaleExtent([1, 8])
    .on("zoom", zoomed));

  // Resolve the force layout before pagedown takes the PDF snapshot.
  for (let i = 0; i < 200; ++i) simulation.tick();
  ticked();
  fitToCanvas();

  function ticked() {
    link
      .attr("x1", d => d.source.x)
      .attr("y1", d => d.source.y)
      .attr("x2", d => d.target.x)
      .attr("y2", d => d.target.y);

    node
      .attr("cx", d => d.x)
      .attr("cy", d => d.y);
  }

  function fitToCanvas() {
    const xExtent = d3.extent(nodes, d => d.x);
    const yExtent = d3.extent(nodes, d => d.y);
    const graphWidth = Math.max(xExtent[1] - xExtent[0], 1);
    const graphHeight = Math.max(yExtent[1] - yExtent[0], 1);
    const padding = 10;
    const scale = Math.min(
      (width - 2 * padding) / graphWidth,
      (height - 2 * padding) / graphHeight
    );
    const translateX = width / 2 - scale * (xExtent[0] + xExtent[1]) / 2;
    const translateY = height / 2 - scale * (yExtent[0] + yExtent[1]) / 2;
    g.attr("transform", `translate(${translateX},${translateY}) scale(${scale})`);
  }

  function zoomed() {
    g.attr("transform", d3.event.transform);
  }

  function drag(forceSimulation) {
    function dragstarted(d) {
      if (!d3.event.active) forceSimulation.alphaTarget(0.3).restart();
      d.fx = d.x;
      d.fy = d.y;
    }

    function dragged(d) {
      d.fx = d3.event.x;
      d.fy = d3.event.y;
    }

    function dragended(d) {
      if (!d3.event.active) forceSimulation.alphaTarget(0);
      d.fx = null;
      d.fy = null;
    }

    return d3.drag()
      .on("start", dragstarted)
      .on("drag", dragged)
      .on("end", dragended);
  }
}
