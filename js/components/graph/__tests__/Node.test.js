import React from "react"
import { act, screen, render } from "@testing-library/react"
import Node from "../Node"
import TestGraph from "./TestGraph"
import { userEvent } from "@testing-library/user-event"

describe("Hybrid Node", () => {
  it("should match snapshot", async () => {
    const hybridNodeProps = {
      JSON: {
        fill: "#888888",
        graph: 1,
        height: 24,
        id_: "h46",
        pos: [18.168848, 471.586698],
        stroke: "",
        text: [
          {
            align: "begin",
            fill: "",
            graph: 1,
            pos: [20.753048200000002, 481.389408],
            rId: "text454",
            text: "CSC318/418/",
            type_: "Hybrid",
            width: 65.207497,
          },
          {
            align: "begin",
            fill: "",
            graph: 1,
            pos: [32.698848, 493.640408],
            rId: "text456",
            text: "301/384",
            length: 2,
            type_: "Hybrid",
            width: 65.207497,
          },
        ],
        type_: "Hybrid",
        width: 65.207497,
      },
      childs: ["csc404"],
      className: "hybrid",
      hybrid: true,
      inEdges: [],
      logicalType: "AND",
      outEdges: ["p32"],
      parents: ["csc301", "csc318", "csc384", "csc418"],
      svg: {
        onKeyDown: jest.fn(),
      },
      status: "inactive",
      selected: false,
    }
    await act(async () => render(<Node {...hybridNodeProps} />))
    const nodeElement = screen.getByText("CSC318/418/").closest("g")
    expect(nodeElement).toMatchSnapshot()
  })

  it("should have the 'hybrid' CSS class", async () => {
    const graph = await TestGraph.build()
    const hybrid101 = graph.getByTestId("h(aaa101)")
    expect(hybrid101.classList.contains("hybrid")).toBe(true)
  })
  it("shouldn't do anything when you hover or click it", async () => {
    const user = userEvent.setup()
    const graph = await TestGraph.build()
    const hybrid101 = graph.getByTestId("h(aaa101)")

    // convert DOMTokenList to object so we can deep copy
    const cssClassDeepCopy = JSON.parse(JSON.stringify(hybrid101.classList))

    await user.click(hybrid101)
    // need to convert the classList into an object on order to use Jest's compare
    expect({ ...hybrid101.classList }).toEqual(cssClassDeepCopy)
    await user.click(hybrid101)
    expect({ ...hybrid101.classList }).toEqual(cssClassDeepCopy)
    await user.hover(hybrid101)
    expect({ ...hybrid101.classList }).toEqual(cssClassDeepCopy)
    await user.unhover(hybrid101)
    expect({ ...hybrid101.classList }).toEqual(cssClassDeepCopy)
  })
  it("should be 'inactive' when it's prereq parent is NOT met", async () => {
    const graph = await TestGraph.build()
    const hybrid101 = graph.getByTestId("h(aaa101)")
    expect(hybrid101.classList.contains("inactive")).toBe(true)
  })
  it("should be 'active' when its prereq parent is met", async () => {
    const user = userEvent.setup()
    const graph = await TestGraph.build()
    const hybrid101 = graph.getByTestId("h(aaa101)")
    const aaa101 = graph.getByTestId("aaa101")
    await user.click(aaa101)
    expect(hybrid101.classList.contains("active")).toBe(true)
  })

  it("should be 'missing' if not 'active' and it's an unmet prereq of the currently hovered course", async () => {
    const user = userEvent.setup()
    const graph = await TestGraph.build()
    const hybrid101 = graph.getByTestId("h(aaa101)")
    const aaa303 = graph.getByTestId("aaa303")

    await user.hover(aaa303)
    expect(hybrid101.classList.contains("missing")).toBe(true)
  })

  it("Clicking the reset selections clears the Selected hybrid node", async () => {
    const user = userEvent.setup()
    const graph = await TestGraph.build()
    const hybrid101 = graph.getByTestId("h(aaa101)")
    await user.click(hybrid101)
    const aaa101 = graph.getByTestId("aaa101")
    await user.click(aaa101)
    expect(hybrid101.classList.contains("active")).toBe(true)

    await user.click(graph.getByTestId("test-reset"))
    expect(hybrid101.classList.contains("inactive")).toBe(true)
  })
})

describe("Course Node", () => {
  it("should match snapshot", async () => {
    const courseProps = {
      JSON: {
        fill: "#5dd5b8",
        graph: 1,
        height: 30,
        id_: "csc108",
        pos: [594.294128, 38.09390799999999],
        stroke: "",
        text: [
          {
            align: "begin",
            fill: "",
            graph: 1,
            pos: [596.555968, 59.379107999999995],
            rId: "text102",
            text: "CSC108",
            type_: "Node",
            width: 65,
          },
        ],
        width: 65,
      },
      childs: ["csc148"],
      className: "node",
      highlighted: false,
      hybrid: false,
      inEdges: [],
      onClick: jest.fn(),
      onMouseEnter: jest.fn(),
      onMouseLeave: jest.fn(),
      outEdges: ["p6"],
      parents: [],
      svg: {},
      status: "takeable",
      selected: false,
    }
    await act(async () => render(<Node {...courseProps} />))
    const nodeElement = screen.getByText("CSC108").closest("g")
    expect(nodeElement).toMatchSnapshot()
  })
  it("should have the CSS class: 'node'", async () => {
    const graph = await TestGraph.build()
    const aaa100 = graph.getByTestId("aaa100")
    expect(aaa100.classList.contains("node")).toBe(true)
  })

  describe("Unselected Course Node", () => {
    it("should be 'takeable' if it has no prereqs", async () => {
      const graph = await TestGraph.build()
      const aaa101 = graph.getByTestId("aaa101")
      expect(aaa101.classList.contains("takeable")).toBe(true)
    })
    it("should be 'inactive' if the prereqs are NOT met", async () => {
      const graph = await TestGraph.build()
      const aaa201 = graph.getByTestId("aaa201")
      expect(aaa201.classList.contains("inactive")).toBe(true)
    })
    it("should be 'takeable' if the prereqs are met", async () => {
      const user = userEvent.setup()
      const graph = await TestGraph.build()
      const aaa101 = graph.getByTestId("aaa101")
      const aaa201 = graph.getByTestId("aaa201")
      await user.click(aaa101) // the only prereq for AAA201
      expect(aaa201.classList.contains("takeable")).toBe(true)
    })
    it('should be "missing" when unselected and hovered over', async () => {
      const user = userEvent.setup()
      const graph = await TestGraph.build()
      const aaa100 = graph.getByTestId("aaa100")
      await user.hover(aaa100)
      expect(aaa100.classList.contains("missing")).toBe(true)
    })

    it("when hovered, should set all unmet prereqs and itself as 'missing'", async () => {
      const user = userEvent.setup()
      const graph = await TestGraph.build()
      const aaa101 = graph.getByTestId("aaa101")
      const aaa201 = graph.getByTestId("aaa201")
      const aaa102 = graph.getByTestId("aaa102")
      const aaa303 = graph.getByTestId("aaa303")

      await user.hover(aaa303)
      expect(aaa101.classList.contains("missing")).toBe(true)
      expect(aaa102.classList.contains("missing")).toBe(true)
      expect(aaa201.classList.contains("missing")).toBe(true)
      expect(aaa303.classList.contains("missing")).toBe(true)
    })
  })

  describe("Selected Course Node", () => {
    it("with met prereqs should 'active'", async () => {
      const user = userEvent.setup()
      const graph = await TestGraph.build()
      const aaa100 = graph.getByTestId("aaa100")
      await user.click(aaa100)
      expect(aaa100.classList.contains("active")).toBe(true)
    })
    describe("selected course with un-met prereqs", () => {
      it("should be 'overridden' (if you don't hover over it)", async () => {
        const user = userEvent.setup()
        const graph = await TestGraph.build()
        const aaa201 = graph.getByTestId("aaa201")
        await user.click(aaa201)
        expect(aaa201.classList.contains("overridden")).toBe(true)
      })

      it("'overridden' course counts as a satisfied prereq (acts like 'active')", async () => {
        const user = userEvent.setup()
        const graph = await TestGraph.build()
        const aaa201 = graph.getByTestId("aaa201")
        const aaa202 = graph.getByTestId("aaa202")
        await user.click(aaa201)
        expect(aaa201.classList.contains("overridden")).toBe(true)
        expect(aaa202.classList.contains("takeable")).toBe(true)
      })

      it("hovering over a course with an 'overridden' prereq does not mark the 'overridden' unmet prereqs as 'missing'", async () => {
        const user = userEvent.setup()
        const graph = await TestGraph.build()
        const aaa101 = graph.getByTestId("aaa101")
        const aaa201 = graph.getByTestId("aaa201")
        const aaa202 = graph.getByTestId("aaa202")
        await user.click(aaa201)
        await user.hover(aaa202)
        // not missing because aaa201 is overridden
        expect(aaa101.classList.contains("takeable")).toBe(true)
      })

      it("selected and hovered over: sets itself and all unmet prereqs to be 'missing'", async () => {
        const user = userEvent.setup()
        const graph = await TestGraph.build()
        const aaa101 = graph.getByTestId("aaa101")
        const aaa201 = graph.getByTestId("aaa201")
        const aaa102 = graph.getByTestId("aaa102")
        const aaa303 = graph.getByTestId("aaa303")

        await user.click(aaa303)
        await user.unhover(aaa303) // needed to move mouse away

        expect(aaa101.classList.contains("takeable")).toBe(true)
        expect(aaa102.classList.contains("takeable")).toBe(true)
        expect(aaa201.classList.contains("inactive")).toBe(true)
        expect(aaa303.classList.contains("overridden")).toBe(true)

        await user.hover(aaa303)

        expect(aaa101.classList.contains("missing")).toBe(true)
        expect(aaa102.classList.contains("missing")).toBe(true)
        expect(aaa201.classList.contains("missing")).toBe(true)
        expect(aaa303.classList.contains("missing")).toBe(true)
      })

      it("selected + hovered over + unmet prereqs: 'missing'", async () => {
        const user = userEvent.setup()
        const graph = await TestGraph.build()
        const aaa303 = graph.getByTestId("aaa303")
        await user.click(aaa303)
        expect(aaa303.classList.contains("overridden")).toBe(true)

        await user.unhover(aaa303) // needed to allow hover after click
        await user.hover(aaa303)
        expect(aaa303.classList.contains("missing")).toBe(true)
      })
      it("Clicking the reset selections clears the Selected course node with parents", async () => {
        const user = userEvent.setup()
        const graph = await TestGraph.build()
        const aaa101 = graph.getByTestId("aaa101")
        const aaa201 = graph.getByTestId("aaa201")
        await user.click(aaa101)
        expect(aaa201.classList.contains("takeable")).toBe(true)

        await user.click(graph.getByTestId("test-reset"))
        expect(aaa201.classList.contains("inactive")).toBe(true)
      })

      it("Clicking the reset selections clears the Selected course node with no parents", async () => {
        const user = userEvent.setup()
        const graph = await TestGraph.build()
        const aaa101 = graph.getByTestId("aaa101")
        await user.click(aaa101)

        expect(aaa101.classList.contains("active")).toBe(true)

        await user.click(graph.getByTestId("test-reset"))
        expect(aaa101.classList.contains("takeable")).toBe(true)
      })
    })
  })
})
