import React from "react"

interface InfoBoxProps {
  showInfoBox: boolean
  nodeId: string
  courseLabel?: string
  xPos: number
  yPos: number
  onClick: () => void
  onMouseEnter: () => void
  onMouseLeave: () => void
}

/**
 * Returns the accessible name of the Info button, e.g. "More information about CSC236H1".
 * @param courseLabel The course's text as shown on its node
 */
export function getInfoBoxA11yLabel(courseLabel: string): string {
  return `More information about ${courseLabel}`
}

export default function InfoBox({
  showInfoBox,
  nodeId,
  courseLabel,
  xPos,
  yPos,
  onClick,
  onMouseEnter,
  onMouseLeave,
}: InfoBoxProps) {
  // guard against rendering with no course
  if (!nodeId) {
    return null
  }

  const className = showInfoBox ? "tooltip-group-display" : "tooltip-group-hidden"

  const rectAttrs = {
    id: nodeId + "-tooltip" + "-rect",
    x: xPos,
    y: yPos,
    rx: "4",
    ry: "4",
    fill: "white",
    stroke: "black",
    strokeWidth: "2",
    width: "60",
    height: "30",
  }

  const textAttrs = {
    id: nodeId + "-tooltip" + "-text",
    x: xPos + 60 / 2 - 18,
    y: yPos + 30 / 2 + 6,
  }

  // Lets keyboard users open the course's information, like a native button
  const onKeyDown = (event: React.KeyboardEvent<SVGGElement>) => {
    if (event.key === "Enter" || event.key === " ") {
      event.preventDefault()
      onClick()
    }
  }

  return (
    <g
      id="infoBox"
      className={className}
      role="button"
      aria-label={getInfoBoxA11yLabel(courseLabel || nodeId.toUpperCase())}
      aria-hidden={showInfoBox ? undefined : true}
      tabIndex={showInfoBox ? 0 : undefined}
      onClick={onClick}
      onKeyDown={showInfoBox ? onKeyDown : undefined}
      onMouseEnter={onMouseEnter}
      onMouseLeave={onMouseLeave}
    >
      <rect {...rectAttrs} />
      <text {...textAttrs}>Info</text>
    </g>
  )
}
