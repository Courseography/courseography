import React from "react"
import InfoBox, { getInfoBoxA11yLabel } from "../InfoBox"
import TestGraph from "./TestGraph"
import { waitFor, act, screen, render, fireEvent } from "@testing-library/react"

import { userEvent } from "@testing-library/user-event"

describe("InfoBox", () => {
  it("should match snapshot", async () => {
    const infoBoxProps = {
      onClick: jest.fn(),
      onMouseDown: jest.fn(),
      onMouseLeave: jest.fn(),
      nodeId: "aaa100",
      showInfoBox: false,
      xPos: 0,
      yPos: 0,
    }
    await act(async () => render(<InfoBox {...infoBoxProps} />))
    const infoBoxElement = screen.getByText("Info").closest("g")
    expect(infoBoxElement).toMatchSnapshot()
  })

  it("should appear when hovering over a course", async () => {
    const user = userEvent.setup()
    const graph = await TestGraph.build()
    const aaa100 = graph.getByTestId("aaa100")

    await user.hover(aaa100)
    const infoBox = graph.getNodeByText("Info")
    expect(infoBox.classList.contains("tooltip-group-display")).toBe(true)
  })

  it("should remain visible when hovering over the InfoBox itself", async () => {
    const user = userEvent.setup()
    const graph = await TestGraph.build()
    const aaa100 = graph.getByTestId("aaa100")

    await user.hover(aaa100)
    const infoBox = graph.getNodeByText("Info")
    expect(infoBox.classList.contains("tooltip-group-display")).toBe(true)

    await user.hover(infoBox)

    await waitFor(() => {
      expect(infoBox.classList.contains("tooltip-group-display")).toBe(true)
    })
  })

  it("should disappear a second after the the cursor isn't hovered over the course", async () => {
    const user = userEvent.setup()
    const graph = await TestGraph.build()
    const aaa100 = graph.getByTestId("aaa100")

    await user.hover(aaa100)
    const infoBox = graph.getNodeByText("Info")
    expect(infoBox.classList.contains("tooltip-group-display")).toBe(true)

    await user.unhover(aaa100)

    await waitFor(() => {
      expect(infoBox.classList.contains("tooltip-group-hidden")).toBe(true)
    })
  }, 5000)

  it("Pressing on the info box should create a new pop up", async () => {
    const user = userEvent.setup()
    const graph = await TestGraph.build()
    const aaa100 = graph.getByTestId("aaa100")
    await user.hover(aaa100)
    const infoBox = graph.getNodeByText("Info")
    await user.click(infoBox)

    await waitFor(() => {
      expect(graph.textExists(/AAA Thinking/)).toBe(true)
    })
  })

  it("should not render when no course is active (infoBoxNodeId is empty)", async () => {
    const graph = await TestGraph.build()
    expect(graph.rtlGraph.queryByText("Info")).toBeNull()
  })

  describe("accessibility", () => {
    const infoBoxProps = {
      onClick: jest.fn(),
      onMouseEnter: jest.fn(),
      onMouseLeave: jest.fn(),
      nodeId: "mat224h1mat247h1",
      xPos: 0,
      yPos: 0,
    }

    it("builds the label from the course's text", () => {
      expect(getInfoBoxA11yLabel("CSC236H1")).toBe("More information about CSC236H1")
    })

    it("is a button labelled with the course's text when shown", () => {
      render(
        <svg>
          <InfoBox
            {...infoBoxProps}
            courseLabel="MAT224H1/MAT247H1"
            showInfoBox={true}
          />
        </svg>
      )
      const button = screen.getByRole("button", {
        name: "More information about MAT224H1/MAT247H1",
      })
      expect(button.getAttribute("tabindex")).toBe("0")
      expect(button.hasAttribute("aria-hidden")).toBe(false)
    })

    it("falls back to the node id when there's no course label", () => {
      render(
        <svg>
          <InfoBox {...infoBoxProps} nodeId="csc236h1" showInfoBox={true} />
        </svg>
      )
      expect(
        screen.getByRole("button", { name: "More information about CSC236H1" })
      ).not.toBeNull()
    })

    it("is hidden from screen readers and the tab order while hidden", () => {
      render(
        <svg>
          <InfoBox
            {...infoBoxProps}
            courseLabel="MAT224H1/MAT247H1"
            showInfoBox={false}
          />
        </svg>
      )
      expect(screen.queryByRole("button")).toBeNull()
      const infoBox = screen.getByText("Info").closest("g")
      expect(infoBox.getAttribute("aria-hidden")).toBe("true")
      expect(infoBox.hasAttribute("tabindex")).toBe(false)
    })

    it.each(["{Enter}", " "])(
      "calls onClick when %s is pressed while shown",
      async key => {
        const user = userEvent.setup()
        const onClick = jest.fn()
        render(
          <svg>
            <InfoBox {...infoBoxProps} onClick={onClick} showInfoBox={true} />
          </svg>
        )
        screen.getByRole("button").focus()
        await user.keyboard(key)
        expect(onClick).toHaveBeenCalledTimes(1)
      }
    )

    it("ignores Enter while hidden", () => {
      const onClick = jest.fn()
      render(
        <svg>
          <InfoBox {...infoBoxProps} onClick={onClick} showInfoBox={false} />
        </svg>
      )
      // The hidden tooltip can't be focused, so send the key press to it directly
      fireEvent.keyDown(screen.getByText("Info").closest("g"), { key: "Enter" })
      expect(onClick).not.toHaveBeenCalled()
    })

    it("opens the course's information when Enter is pressed on the shown Info button", async () => {
      const user = userEvent.setup()
      const graph = await TestGraph.build()
      await user.hover(graph.getByTestId("aaa100"))

      const infoButton = screen.getByRole("button", {
        name: "More information about AAA100",
      })
      infoButton.focus()
      await user.keyboard("{Enter}")

      await waitFor(() => {
        expect(graph.textExists(/AAA Thinking/)).toBe(true)
      })
    })
  })
})
