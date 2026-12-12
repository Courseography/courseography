import React from "react"
import TestGraph from "./TestGraph"
import { act, fireEvent, render, screen, within } from "@testing-library/react"
import { ZOOM_INCREMENT, KEYBOARD_PANNING_INCREMENT } from "../Graph"
import { Graph } from "../Graph"
import { getGraphA11yDescription } from "../a11y"
import testData from "../__mocks__/defaultTestData"
import fetchMock from "fetch-mock"
import userEvent from "@testing-library/user-event"

describe("Graph accessibility", () => {
  it("names the graph after the displayed graph and describes it", async () => {
    await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    expect(svg.getAttribute("aria-label")).toBe("Computer Science prerequisite graph")
    // The test graph has no area labels, so the description has no examples
    expect(svg.querySelector(":scope > desc").textContent).toBe(
      getGraphA11yDescription([])
    )
  })

  it("gives the graph's own area labels as examples in its description", async () => {
    const labelledData = {
      ...testData,
      texts: [
        ...testData.texts,
        { graph: 1, rId: "tspan1", text: "Theory of Computing", pos: [0, 0], fill: "" },
        { graph: 1, rId: "tspan2", text: "Computer Systems", pos: [0, 20], fill: "" },
      ],
    }
    fetchMock.get(
      "http://localhost/get-json-data?graphName=Labelled+Graph",
      labelledData
    )

    render(<Graph graphName="Labelled Graph" start_blank={false} />)
    await screen.findByText("Theory of Computing")

    const svg = document.querySelector("#main-graph")
    expect(svg.getAttribute("aria-label")).toBe("Labelled Graph prerequisite graph")
    expect(svg.querySelector(":scope > desc").textContent).toContain(
      "such as Theory of Computing, and Computer Systems."
    )
  })

  it("labels the course areas and courses groups", async () => {
    await TestGraph.build()
    expect(screen.getByRole("group", { name: "Course areas" }).id).toBe("regions")
    expect(screen.getByRole("group", { name: "Courses" }).id).toBe("nodes")
  })

  it("hides the and/or nodes and arrows from screen readers", async () => {
    await TestGraph.build()
    expect(document.querySelector("#bools").getAttribute("aria-hidden")).toBe("true")
    expect(document.querySelector("#edges").getAttribute("aria-hidden")).toBe("true")
  })

  it("hides the region shapes but keeps the region labels readable", () => {
    // The test graph data has no regions or labels, so render them directly
    const graph = new Graph(Graph.defaultProps)
    const regionsJSON = {
      region1: {
        id_: "region1",
        points: [
          [0, 0],
          [10, 0],
          [10, 10],
        ],
        fill: "#fff",
      },
    }
    const labelsJSON = {
      tspan1: { rId: "tspan1", pos: [5, 5], fill: "#000", text: "Theory of Computing" },
    }
    const { container } = render(
      <svg>{graph.renderRegionsLabels(regionsJSON, labelsJSON)}</svg>
    )

    expect(container.querySelector(".region").getAttribute("aria-hidden")).toBe("true")
    const label = screen.getByText("Theory of Computing")
    expect(label.hasAttribute("aria-hidden")).toBe(false)
  })

  it("labels each course and hybrid node with its text, as a single button or image", async () => {
    await TestGraph.build()
    const courseNode = document.querySelector("#nodes .node")
    const hybridNode = document.querySelector("#nodes .hybrid")
    expect(hybridNode).not.toBeNull()
    expect(courseNode.getAttribute("role")).toBe("button")
    expect(hybridNode.getAttribute("role")).toBe("img")
    for (const node of [courseNode, hybridNode]) {
      const text = [...node.querySelectorAll("text")].map(t => t.textContent).join("")
      expect(node.getAttribute("aria-label")).toBe(text)
    }
    expect(screen.getByRole("button", { name: "AAA100" }).id).toBe("aaa100")
  })

  it("describes each course's status", async () => {
    await TestGraph.build()
    const description = id =>
      document.getElementById(id).querySelector("desc").textContent
    expect(description("aaa100")).toBe("Not selected, all prerequisites satisfied")
    expect(description("aaa201")).toBe("Not selected, some prerequisites missing")
  })

  it("describes a hybrid node as missing until its courses are selected", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const hybrid101 = screen.getByTestId("h(aaa101)")
    expect(hybrid101.querySelector("desc").textContent).toBe("Course(s) missing")
    await user.click(screen.getByText("AAA101"))
    expect(hybrid101.classList.contains("active")).toBe(true)
    expect(hybrid101.querySelector("desc").textContent).toBe("Course(s) selected")
  })

  it("updates a course's description when it or its prerequisites are selected", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    // AAA201 and AAA102 => AAA303
    const aaa303 = document.getElementById("aaa303")
    await user.click(screen.getByText("AAA303"))
    expect(aaa303.classList.contains("overridden")).toBe(true)
    expect(aaa303.querySelector("desc").textContent).toBe(
      "Selected, some prerequisites missing"
    )
    await user.click(screen.getByText("AAA102"))
    await user.click(screen.getByText("AAA201"))
    expect(aaa303.classList.contains("active")).toBe(true)
    expect(aaa303.querySelector("desc").textContent).toBe(
      "Selected, all prerequisites satisfied"
    )
  })

  it("keeps courses' and hybrid nodes' descriptions while hovering marks them as missing", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    // AAA201 and AAA102 => AAA303
    await user.hover(screen.getByText("AAA303"))
    for (const id of ["aaa303", "aaa201"]) {
      const node = document.getElementById(id)
      expect(node.classList.contains("missing")).toBe(true)
      expect(node.querySelector("desc").textContent).toBe(
        "Not selected, some prerequisites missing"
      )
    }
    const hybrid101 = screen.getByTestId("h(aaa101)")
    expect(hybrid101.classList.contains("missing")).toBe(true)
    expect(hybrid101.querySelector("desc").textContent).toBe("Course(s) missing")
  })

  it("keeps the spotlight around hovered courses inside the labelled node", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    await user.hover(screen.getByText("AAA303"))
    const spotlights = document.querySelectorAll(".spotlight, .spotlight-focus")
    expect(spotlights.length).toBeGreaterThan(0)
    spotlights.forEach(spotlight =>
      expect(spotlight.closest('[role="button"]')).not.toBeNull()
    )
  })
})

const getViewBox = () => document.querySelector("#main-graph").getAttribute("viewBox")

describe("Course node keyboard access", () => {
  const courseButton = name => screen.getByRole("button", { name })

  it("makes each course a toggle button in the Tab order, and not the hybrid nodes", async () => {
    await TestGraph.build()
    const aaa100 = courseButton("AAA100")
    expect(aaa100.getAttribute("tabindex")).toBe("0")
    expect(aaa100.getAttribute("aria-pressed")).toBe("false")
    expect(document.querySelector("#nodes .hybrid").hasAttribute("tabindex")).toBe(
      false
    )
  })

  it("reaches the courses with Tab", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const firstCourse = document.querySelector("#nodes .node")
    for (let i = 0; i < 50 && document.activeElement !== firstCourse; i++) {
      await user.tab()
    }
    expect(document.activeElement).toBe(firstCourse)
  })

  it.each([
    ["Enter", "{Enter}"],
    ["Space", " "],
  ])(
    "selects and deselects a course when %s is pressed on it",
    async (_keyName, key) => {
      const user = userEvent.setup()
      await TestGraph.build()
      const aaa100 = courseButton("AAA100")
      aaa100.focus()
      await user.keyboard(key)
      expect(aaa100.classList.contains("active")).toBe(true)
      expect(aaa100.getAttribute("aria-pressed")).toBe("true")
      expect(screen.getByTestId("test AAA100")).not.toBeNull()
      await user.keyboard(key)
      expect(aaa100.classList.contains("takeable")).toBe(true)
      expect(aaa100.getAttribute("aria-pressed")).toBe("false")
    }
  )

  it.each([
    ["Cmd", "{Meta>}{Enter}{/Meta}"],
    ["Ctrl", "{Control>}{Enter}{/Control}"],
    ["Alt", "{Alt>}{Enter}{/Alt}"],
  ])(
    "doesn't select a course when Enter is pressed with %s",
    async (_keyName, keys) => {
      const user = userEvent.setup()
      await TestGraph.build()
      const aaa100 = courseButton("AAA100")
      aaa100.focus()
      await user.keyboard(keys)
      expect(aaa100.getAttribute("aria-pressed")).toBe("false")
      expect(screen.queryByTestId("test AAA100")).toBeNull()
    }
  )

  it("selects a course only once when Enter is held down", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const aaa100 = courseButton("AAA100")
    aaa100.focus()
    // Holding Enter sends a second keydown with `repeat`, which would deselect it again
    await user.keyboard("{Enter>2}")
    expect(aaa100.classList.contains("active")).toBe(true)
  })

  it("shows a course's missing prerequisites and Info tooltip while it's focused", async () => {
    await TestGraph.build()
    // AAA201 and AAA102 => AAA303
    const aaa303 = courseButton("AAA303")
    act(() => aaa303.focus())
    expect(aaa303.querySelector(".spotlight")).not.toBeNull()
    expect(document.getElementById("aaa201").classList.contains("missing")).toBe(true)
    const infoBox = screen.getByRole("button", {
      name: "More information about AAA303",
    })
    expect(infoBox.classList.contains("tooltip-group-display")).toBe(true)

    act(() => aaa303.blur())
    expect(aaa303.querySelector(".spotlight")).toBeNull()
    expect(document.getElementById("aaa201").classList.contains("missing")).toBe(false)
  })

  it("doesn't focus a course when it's clicked", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const aaa100 = courseButton("AAA100")
    await user.click(aaa100)
    expect(aaa100.classList.contains("active")).toBe(true)
    expect(document.activeElement).not.toBe(aaa100)
  })

  /**
   * jsdom doesn't lay out the page, so gives the graph a 500x400 pixel view showing one
   * graph unit per pixel, and puts AAA100 at the given position on the screen.
   * @return the viewBox's x and y before AAA100 is focused
   */
  const layOutGraph = aaa100Rect => {
    const svg = document.querySelector("#main-graph")
    const [x, y, , height] = getViewBox().split(" ").map(Number)
    Object.defineProperty(document.getElementById("react-graph"), "clientHeight", {
      value: 400,
    })
    Object.defineProperty(svg, "viewBox", { value: { baseVal: { height } } })
    svg.getScreenCTM = () => ({ a: 1 })
    svg.getBoundingClientRect = () => ({ left: 0, right: 500, top: 0, bottom: 400 })
    courseButton("AAA100").getBoundingClientRect = () => aaa100Rect
    return [x, y]
  }

  it.each([
    ["right", { left: 480, right: 530, top: 100, bottom: 130 }, 50, 0],
    ["left", { left: -30, right: 20, top: 100, bottom: 130 }, -50, 0],
    ["bottom", { left: 100, right: 150, top: 380, bottom: 410 }, 0, 30],
    ["top", { left: 100, right: 150, top: -20, bottom: 10 }, 0, -40],
  ])(
    "pans a focused course past the %s edge just far enough to be in view",
    async (_edge, aaa100Rect, dx, dy) => {
      await TestGraph.build()
      const [x, y] = layOutGraph(aaa100Rect)
      act(() => courseButton("AAA100").focus())
      const [newX, newY] = getViewBox().split(" ").map(Number)
      expect(newX).toBeCloseTo(x + dx)
      expect(newY).toBeCloseTo(y + dy)
    }
  )

  it("doesn't pan to a focused course that's already in view", async () => {
    await TestGraph.build()
    layOutGraph({ left: 100, right: 150, top: 100, bottom: 130 })
    const viewBox = getViewBox()
    act(() => courseButton("AAA100").focus())
    expect(getViewBox()).toBe(viewBox)
  })
})

describe("Graph controls", () => {
  it("gives the zoom and reset buttons accessible names", async () => {
    await TestGraph.build()
    expect(screen.getByRole("button", { name: "Zoom in" })).not.toBeNull()
    expect(screen.getByRole("button", { name: "Zoom out" })).not.toBeNull()
    expect(screen.getByRole("button", { name: "Reset View" })).not.toBeNull()
  })

  it.each(["Zoom in", "Zoom out"])(
    "zooms when Enter is pressed on the focused %s button",
    async name => {
      const user = userEvent.setup()
      await TestGraph.build()
      const initialViewBox = getViewBox()
      screen.getByRole("button", { name }).focus()
      await user.keyboard("{Enter}")
      expect(getViewBox()).not.toBe(initialViewBox)
    }
  )

  it("resets the view when Enter is pressed on the focused Reset View button", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const initialViewBox = getViewBox()
    await user.click(screen.getByRole("button", { name: "Zoom in" }))
    expect(getViewBox()).not.toBe(initialViewBox)

    screen.getByRole("button", { name: "Reset View" }).focus()
    await user.keyboard("{Enter}")
    expect(getViewBox()).toBe(initialViewBox)
  })
})

describe("Graph Navigation", () => {
  it("Should pan right when the right arrow key is pressed", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialX = parseInt(svg.getAttribute("viewBox").split(" ")[0])
    await user.keyboard("{ArrowRight}")
    const newX = parseInt(svg.getAttribute("viewBox").split(" ")[0])
    const expected = initialX - KEYBOARD_PANNING_INCREMENT
    expect(newX).toBe(expected)
  })

  it("Should pan left when the left arrow key is pressed", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialX = parseInt(svg.getAttribute("viewBox").split(" ")[0])
    await user.keyboard("{ArrowLeft}")
    const newX = parseInt(svg.getAttribute("viewBox").split(" ")[0])
    const expected = initialX + KEYBOARD_PANNING_INCREMENT
    expect(newX).toBe(expected)
  })

  it("Should pan down when the down arrow key is pressed", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialY = parseInt(svg.getAttribute("viewBox").split(" ")[1])
    await user.keyboard("{ArrowDown}")
    const newY = parseInt(svg.getAttribute("viewBox").split(" ")[1])
    const expected = initialY - KEYBOARD_PANNING_INCREMENT
    expect(newY).toBe(expected)
  })

  it("Should pan up when the up arrow key is pressed", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialY = parseInt(svg.getAttribute("viewBox").split(" ")[1])
    await user.keyboard("{ArrowUp}")
    const newY = parseInt(svg.getAttribute("viewBox").split(" ")[1])
    const expected = initialY + KEYBOARD_PANNING_INCREMENT
    expect(newY).toBe(expected)
  })

  it("Should zoom in when the user presses the + key", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialDims = svg
      .getAttribute("viewBox")
      .split(" ")
      .splice(2)
      .map(dim => parseFloat(dim))
    await user.keyboard("{+}")
    const newDims = svg
      .getAttribute("viewBox")
      .split(" ")
      .splice(2)
      .map(dim => parseFloat(dim))
    const expectedDims = initialDims.map(dim => dim * (1 - ZOOM_INCREMENT))

    expect(newDims[0]).toBe(expectedDims[0])
    expect(newDims[1]).toBe(expectedDims[1])
  })

  it("Should zoom out when the user presses the - key", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialDims = svg
      .getAttribute("viewBox")
      .split(" ")
      .splice(2)
      .map(dim => parseFloat(dim))
    await user.keyboard("{-}")
    const newDims = svg
      .getAttribute("viewBox")
      .split(" ")
      .splice(2)
      .map(dim => parseFloat(dim))
    const expectedDims = initialDims.map(dim => dim * (1 + ZOOM_INCREMENT))

    expect(newDims[0]).toBe(expectedDims[0])
    expect(newDims[1]).toBe(expectedDims[1])
  })

  it("Should pan when the user clicks and drags", async () => {
    const user = userEvent.setup()
    await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialX = parseInt(svg.getAttribute("viewBox").split(" ")[0])
    const initialY = parseInt(svg.getAttribute("viewBox").split(" ")[1])

    await user.pointer([
      { keys: "[MouseLeft>]", target: svg, coords: { x: 250, y: 10 } }, // Mouse down
      { coords: { x: 100, y: 20 } }, // Mouse move
      { keys: "[/MouseLeft]" }, // Mouse up
    ])

    const newX = parseInt(svg.getAttribute("viewBox").split(" ")[0])
    const newY = parseInt(svg.getAttribute("viewBox").split(" ")[1])
    const expectedX = initialX + 150
    const expectedY = initialY - 10

    expect(newX).toBe(expectedX)
    expect(newY).toBe(expectedY)
  })

  it("Should pan when the user touches and drags", async () => {
    await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialX = parseInt(svg.getAttribute("viewBox").split(" ")[0])
    const initialY = parseInt(svg.getAttribute("viewBox").split(" ")[1])

    fireEvent.touchStart(svg, { touches: [{ clientX: 250, clientY: 10 }] })
    fireEvent.touchMove(svg, { touches: [{ clientX: 100, clientY: 20 }] })
    fireEvent.touchEnd(svg)

    const newX = parseInt(svg.getAttribute("viewBox").split(" ")[0])
    const newY = parseInt(svg.getAttribute("viewBox").split(" ")[1])
    const expectedX = initialX + 150
    const expectedY = initialY - 10

    expect(newX).toBe(expectedX)
    expect(newY).toBe(expectedY)
  })

  it("Should zoom in when the mouse wheel is scrolled down", async () => {
    const graph = await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialDims = svg
      .getAttribute("viewBox")
      .split(" ")
      .splice(2)
      .map(dim => parseFloat(dim))
    const reactGraph = graph.getByTestId("react-graph")
    fireEvent.wheel(reactGraph, { deltaY: -1 })
    const newDims = svg
      .getAttribute("viewBox")
      .split(" ")
      .splice(2)
      .map(dim => parseFloat(dim))
    const expectedDims = initialDims.map(dim => dim * (1 - ZOOM_INCREMENT))
    expect(newDims[0]).toBe(expectedDims[0])
    expect(newDims[1]).toBe(expectedDims[1])
  })

  it("Should zoom out when the mouse wheel is scrolled up", async () => {
    const graph = await TestGraph.build()
    const svg = document.querySelector("#main-graph")
    const initialDims = svg
      .getAttribute("viewBox")
      .split(" ")
      .splice(2)
      .map(dim => parseFloat(dim))
    const reactGraph = graph.getByTestId("react-graph")
    fireEvent.wheel(reactGraph, { deltaY: 1 })
    const newDims = svg
      .getAttribute("viewBox")
      .split(" ")
      .splice(2)
      .map(dim => parseFloat(dim))
    const expectedDims = initialDims.map(dim => dim * (1 + ZOOM_INCREMENT))
    expect(newDims[0]).toBe(expectedDims[0])
    expect(newDims[1]).toBe(expectedDims[1])
  })
})

describe("Graph rendering RegionGroup", () => {
  it("should match shallow snapshot", () => {
    const regionsJSON = [
      {
        graph: 1,
        points: [
          [17.386348, 281.07376883],
          [17.386348, 14.41568908],
          [316.385978, 14.41576883],
          [316.386348, 281.07376883],
        ],
        isRegion: true,
        stroke: "",
        fill: "#6276b9",
        id_: "p83",
        source: "",
        target: "",
      },
    ]
    const labelsJSON = [
      {
        graph: 1,
        rId: "tspan4346-9",
        text: "Systems",
        pos: [1088.1677413999998, 201.36453113000002],
        fill: "#000000",
        align: "begin",
      },
    ]

    const graph = new Graph({})
    expect(graph.renderRegionsLabels(regionsJSON, labelsJSON)).toMatchSnapshot()
  })
})

describe("EdgeGroup", () => {
  it("should match shallow snapshot", () => {
    const params = {
      edgesJSON: {},
      edgesStatus: {},
    }

    const graph = new Graph({})
    const edgeGroup = graph.renderEdgeGroup(params.edgesJSON, params.edgesStatus)
    expect(edgeGroup).toMatchSnapshot()
  })
})

describe("BoolGroup", () => {
  it("BoolGroup should match shallow snapshot", () => {
    const params = {
      boolsJSON: {},
      boolsStatus: { bool1: "inactive", bool2: "inactive" },
      connections: {},
    }

    const graph = new Graph({})
    const boolGroup = graph.renderBoolGroup(
      params.boolsJSON,
      params.boolsStatus,
      params.connections
    )
    expect(boolGroup).toMatchSnapshot()
  })
})

describe("NodeGroup", () => {
  it("should match shallow snapshot", () => {
    const params = {
      nodeClick: jest.fn(),
      nodeMouseEnter: jest.fn(),
      nodeMouseLeave: jest.fn(),
      nodeMouseDown: jest.fn(),
      onKeyDown: jest.fn(),
      onWheel: jest.fn(),
      nodesStatus: {},
      nodesJSON: {},
      hybridsJSON: {},
      highlightedNodes: [],
      edgesJSON: [],
      connections: {},
      nodeDropshadowFilter: "",
    }

    const graph = new Graph({})
    const nodeGroup = graph.renderNodeGroup(
      params.nodeClick,
      params.nodeMouseEnter,
      params.nodeMouseLeave,
      params.nodeMouseDown,
      params.onKeyDown,
      params.onWheel,
      params.nodesStatus,
      params.nodesJSON,
      params.hybridsJSON,
      params.highlightedNodes,
      params.edgesJSON,
      params.connections,
      params.nodeDropshadowFilter
    )
    expect(nodeGroup).toMatchSnapshot()
  })
})

describe("Dependency Highlighting", () => {
  it("Hovering over course node highlights it and its dependencies", async () => {
    await TestGraph.build()
    const user = userEvent.setup()
    const aaa303 = screen.getByText("AAA303")
    const aaa202 = screen.getByText("AAA201")
    await user.hover(aaa303)
    const aaa303Spotlight = aaa303.closest("svg").querySelector(".spotlight") // aaa303 ellipse
    expect(aaa303Spotlight).not.toBeNull()
    const aaa202Spotlight = aaa202.closest("svg").querySelector(".spotlight") // aaa202 ellipse
    expect(aaa202Spotlight).not.toBeNull()
  })

  it("Hovering over course result in Sidebar search highlights the corresponding node and its dependencies", async () => {
    await TestGraph.build()
    const user = userEvent.setup()
    const sidebar = screen.getByTestId("test-searchDropdown")
    const sidebarExpandButton = screen.getByTestId("test-sidebar-button")
    await user.click(sidebarExpandButton)
    const sidebarInput = screen.getByTestId("test-search-bar")
    await user.tripleClick(sidebarInput)
    await user.keyboard("AAA")
    const aaa100SearchResult = within(sidebar).getByText("AAA100")
    const aaa100Node = screen.getByTestId("aaa100")
    expect(aaa100Node.querySelector(".spotlight")).toBeNull()
    await user.hover(aaa100SearchResult)
    expect(aaa100Node.querySelector(".spotlight")).not.toBeNull()
    await user.unhover(aaa100SearchResult)
    expect(aaa100Node.querySelector(".spotlight")).toBeNull()
  })

  it("Hovering over selected course in Sidebar highlights the corresponding node and its dependencies", async () => {
    await TestGraph.build()
    const user = userEvent.setup()
    const sidebar = screen.getByTestId("test-searchDropdown")
    const sidebarExpandButton = screen.getByTestId("test-sidebar-button")
    await user.click(sidebarExpandButton)
    const sidebarInput = screen.getByTestId("test-search-bar")
    await user.tripleClick(sidebarInput)
    await user.keyboard("AAA303")
    const aaa100SearchResult = within(sidebar).getByText("AAA303")
    await user.click(aaa100SearchResult)
    const aaa100SelectedCourse = screen.getByTestId("test AAA303") // in the `selected` section of the sidebar
    await user.unhover(aaa100SearchResult)
    const aaa100Node = screen.getByTestId("aaa303")
    expect(aaa100Node.querySelector(".spotlight")).toBeNull()
    await user.hover(aaa100SelectedCourse)
    expect(aaa100Node.querySelector(".spotlight")).not.toBeNull()
    await user.unhover(aaa100SelectedCourse)
    expect(aaa100Node.querySelector(".spotlight")).toBeNull()
  })

  it("Hovering over a selected combined course in Sidebar shows its Info tooltip", async () => {
    const combinedNode = {
      ...testData.shapes.find(shape => shape.id_ === "aaa404y1"),
      text: [
        { graph: 1, rId: "text500", text: "AAA501H1/", pos: [300, 165], fill: "" },
        { graph: 1, rId: "text501", text: "AAA502H1", pos: [300, 180], fill: "" },
      ],
      id_: "aaa501h1aaa502h1",
    }
    fetchMock.get("http://localhost/get-json-data?graphName=Combined+Graph", {
      ...testData,
      shapes: [...testData.shapes, combinedNode],
    })
    render(
      <Graph
        graphName="Combined Graph"
        start_blank={false}
        incrementFCECount={() => {}}
      />
    )
    await screen.findByText("AAA502H1")

    const user = userEvent.setup()
    await user.click(screen.getByTestId("test-sidebar-button"))
    await user.click(screen.getByText("AAA502H1"))
    const selectedCourse = screen.getByTestId("test AAA502H1")
    await user.hover(selectedCourse)
    const infoBox = screen.getByRole("button", {
      name: "More information about AAA501H1/AAA502H1",
    })
    expect(infoBox.classList.contains("tooltip-group-display")).toBe(true)
    await user.unhover(selectedCourse)
    expect(screen.getByTestId("aaa501h1aaa502h1")).not.toBeNull()
  })

  it("Lists stored courses selected without their prerequisites in Sidebar", async () => {
    localStorage.setItem("aaa102", "active")
    localStorage.setItem("aaa201", "overridden")
    await TestGraph.build()
    expect(screen.getByTestId("test AAA102")).not.toBeNull()
    expect(screen.getByTestId("test AAA201")).not.toBeNull()
  })

  it("Pressing Enter on a course result in Sidebar search selects the course", async () => {
    await TestGraph.build()
    const user = userEvent.setup()
    await user.click(screen.getByTestId("test-sidebar-button"))
    await user.type(screen.getByTestId("test-search-bar"), "AAA303")
    const searchResult = within(screen.getByTestId("test-searchDropdown")).getByRole(
      "button",
      { name: "AAA303" }
    )
    expect(searchResult.getAttribute("aria-pressed")).toBe("false")
    searchResult.focus()
    await user.keyboard("{Enter}")
    expect(screen.getByTestId("test AAA303")).not.toBeNull()
    expect(searchResult.getAttribute("aria-pressed")).toBe("true")
  })
})
