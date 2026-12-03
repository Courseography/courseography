import React from "react"
import { render } from "@testing-library/react"
import GraphCanvas from "../GraphCanvas"

/**
 * Creates a #react-graph container (optionally inside a #generateRoot) with the given
 * client dimensions, since jsdom does not compute layout.
 */
function createContainer(clientWidth, clientHeight, inGenerate) {
  const reactGraph = document.createElement("div")
  reactGraph.id = "react-graph"
  Object.defineProperty(reactGraph, "clientWidth", { value: clientWidth })
  Object.defineProperty(reactGraph, "clientHeight", { value: clientHeight })

  if (inGenerate) {
    const generateRoot = document.createElement("div")
    generateRoot.id = "generateRoot"
    generateRoot.appendChild(reactGraph)
    document.body.appendChild(generateRoot)
  } else {
    document.body.appendChild(reactGraph)
  }
  return reactGraph
}

const canvasProps = {
  width: 800,
  height: 600,
  zoomFactor: 1,
  horizontalPanFactor: 10,
  verticalPanFactor: 5,
}

describe("GraphCanvas", () => {
  afterEach(() => {
    document.body.innerHTML = ""
  })

  it("Should size the viewBox to the graph dimensions", () => {
    const container = createContainer(1000, 500, false)
    render(<GraphCanvas {...canvasProps} />, { container })

    const svg = document.querySelector("#main-graph")
    expect(svg.getAttribute("viewBox")).toBe("12 6 800 600")
  })

  it("Should expand the viewBox to fill the container on the Generate page", () => {
    const container = createContainer(1000, 500, true)
    render(<GraphCanvas {...canvasProps} />, { container })

    const svg = document.querySelector("#main-graph")
    expect(svg.getAttribute("viewBox")).toBe("-88 6 1000 600")
  })

  it("Should not scale panning when there is no #react-graph container", () => {
    render(<GraphCanvas {...canvasProps} />)

    const svg = document.querySelector("#main-graph")
    expect(svg.getAttribute("viewBox")).toBe("10 5 800 600")
  })

  it("Should render its children inside the svg", () => {
    const container = createContainer(1000, 500, false)
    render(
      <GraphCanvas {...canvasProps}>
        <g id="test-child" />
      </GraphCanvas>,
      { container }
    )

    expect(document.querySelector("#main-graph > #test-child")).not.toBeNull()
  })

  describe("accessibility", () => {
    it("labels the graph and describes it with a <desc>", () => {
      createContainer(1000, 500, false)
      const { container } = render(
        <GraphCanvas
          {...canvasProps}
          a11yName="Computer Science prerequisite graph"
          a11yDescription="Arrows point from each course to the courses that require it."
        />
      )
      const svg = container.querySelector("#main-graph")
      expect(svg.getAttribute("role")).toBe("graphics-document")
      expect(svg.getAttribute("aria-label")).toBe("Computer Science prerequisite graph")
      // A direct child <desc> is automatically the <svg>'s description
      expect(svg.querySelector(":scope > desc").textContent).toBe(
        "Arrows point from each course to the courses that require it."
      )
    })

    it("doesn't also link the description with aria-describedby", () => {
      // Safari exposes a <desc> linked with aria-describedby twice, so VoiceOver reads it twice
      createContainer(1000, 500, false)
      const { container } = render(
        <GraphCanvas {...canvasProps} a11yDescription="A description" />
      )
      expect(
        container.querySelector("#main-graph").hasAttribute("aria-describedby")
      ).toBe(false)
    })

    it("leaves out the description when none is given", () => {
      createContainer(1000, 500, false)
      const { container } = render(<GraphCanvas {...canvasProps} />)
      expect(container.querySelector("#main-graph desc")).toBeNull()
    })

    it("hides the filter and marker definitions from screen readers", () => {
      createContainer(1000, 500, false)
      const { container } = render(<GraphCanvas {...canvasProps} />)
      expect(container.querySelector("defs").getAttribute("aria-hidden")).toBe("true")
    })
  })
})
