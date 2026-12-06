import { parseAnd, type PrereqTree } from "./requirementParser"
import { findRelationship, numCredits } from "./util"
import type { GraphNodeStatus, LoadedGraphData } from "./loadGraphData"

/** The parts of Graph's state that describe the graph's nodes, bools, and their statuses. */
export type GraphState = Pick<
  LoadedGraphData,
  | "nodesJSON"
  | "nodesStatus"
  | "hybridsJSON"
  | "boolsJSON"
  | "boolsStatus"
  | "edgesJSON"
  | "edgesStatus"
  | "connections"
> & {
  highlightedNodesDeps: string[]
}

export type EdgeStatus = "missing" | "inactive" | "takeable" | "active"
export type NodeStatus = "active" | "takeable" | "overridden" | "inactive"
export type BoolStatus = "active" | "inactive"

/**
 * Checks if a node or bool node is currently selected or active.
 * @param state
 * @param nodeId
 * @return whether the node or bool is selected
 */
export function isSelected(state: GraphState, nodeId: string): boolean {
  if (state.nodesStatus[nodeId]) {
    return isSelectedNode(state, nodeId)
  } else {
    return isSelectedBool(state, nodeId)
  }
}

/**
 * Checks whether a node is selected. Course nodes are selected by the user, while
 * hybrid nodes count as selected when they are active.
 * @param state
 * @param nodeId
 * @return whether the node is selected
 */
export function isSelectedNode(state: GraphState, nodeId: string): boolean {
  if (state.nodesJSON[nodeId]) {
    return state.nodesStatus[nodeId].selected
  } else {
    return state.nodesStatus[nodeId].status === "active"
  }
}

/**
 * Checks whether a bool is selected.
 * @param state
 * @param boolId
 * @return whether the bool's status is active
 */
export function isSelectedBool(state: GraphState, boolId: string): boolean {
  return state.boolsStatus[boolId] === "active"
}

/**
 * Checks if the prerequisite courses have been satisfied based on bool type.
 * @param state
 * @param boolId the ID of the bool node.
 * @return whether the bool is satisfied based on its prerequisite nodes.
 */
export function arePrereqsSatisfiedBool(state: GraphState, boolId: string): boolean {
  const parents = state.connections.parents[boolId]
  const logicalType = state.boolsJSON[boolId].text[0].text
  if (logicalType === "and") {
    return parents.every(parent => isSelected(state, parent))
  } else if (logicalType === "or") {
    return parents.some(parent => isSelected(state, parent))
  }
  return false
}

/**
 * Checks whether all prerequisite/preceding nodes for a node are satisfied.
 * @param state
 * @param nodeId the ID of the node.
 * @return whether all of the node's prerequisite nodes are satisfied by the selected courses.
 */
export function arePrereqsSatisfiedNode(state: GraphState, nodeId: string): boolean {
  return state.connections.parents[nodeId].every(parent => {
    if (state.nodesStatus[parent] || state.boolsJSON[parent]) {
      return isSelected(state, parent)
    } else {
      return false
    }
  })
}

/**
 * Checks whether a hybrid node's prereq string is satisfied.
 * @param state
 * @param nodeId the ID of the hybrid node.
 * @return whether the node's text prerequisite string is satisfied by the selected courses.
 */
export function arePrereqsSatisfiedHybrid(state: GraphState, nodeId: string): boolean {
  // Concatenate prereq string
  const hybridNode = state.hybridsJSON[nodeId]
  const hybridText = hybridNode.text.map(textTag => textTag.text).join("")

  // Parse prereq string into a nested list alternating between AND and OR conditions
  const prereqList = parseAnd(hybridText)

  // Recursively check if each prerequisite condition is satisfied within the selected courses
  const nodesList = Object.values(state.nodesJSON)
  const isSelectedCourse = (course: string): boolean => {
    const prereqNode = findRelationship(course, nodesList)
    if (prereqNode !== undefined) {
      return isSelectedNode(state, prereqNode.id_)
    } else {
      return false
    }
  }
  const andSatisfied = (andList: PrereqTree): boolean => {
    if (typeof andList === "string") {
      return isSelectedCourse(andList)
    } else {
      return andList.every(orSatisfied)
    }
  }
  const orSatisfied = (orList: PrereqTree): boolean => {
    if (typeof orList === "string") {
      return isSelectedCourse(orList)
    } else {
      return orList.some(andSatisfied)
    }
  }
  return andSatisfied(prereqList)
}

/**
 * Computes the status of a course or hybrid node from its prerequisites and selection.
 * Hybrid nodes are 'active' or 'inactive' depending on whether their prereq string is
 * satisfied. Course nodes are 'active', 'takeable', 'overridden', or 'inactive' depending
 * on whether the user has selected the course and whether its prereqs are met.
 * @param state
 * @param nodeId
 * @return the node's new status
 */
export function computeNodeStatus(state: GraphState, nodeId: string): NodeStatus {
  if (state.hybridsJSON[nodeId]) {
    return arePrereqsSatisfiedHybrid(state, nodeId) ? "active" : "inactive"
  }

  const selected = isSelected(state, nodeId)
  if (arePrereqsSatisfiedNode(state, nodeId)) {
    return selected ? "active" : "takeable"
  } else {
    return selected ? "overridden" : "inactive"
  }
}

/**
 * Computes the status of a bool from whether its prerequisites are satisfied.
 * @param state
 * @param boolId
 * @return the bool's new status
 */
export function computeBoolStatus(state: GraphState, boolId: string): BoolStatus {
  return arePrereqsSatisfiedBool(state, boolId) ? "active" : "inactive"
}

/**
 * Computes the status of an edge from the statuses of the node/bool it points from/to.
 * @param state
 * @param source the ID of the edge's source node or bool
 * @param target the ID of the edge's target node or bool
 * @return the edge's new status
 */
export function computeEdgeStatus(
  state: GraphState,
  source: string,
  target: string
): EdgeStatus {
  const targetStatus = state.nodesStatus[target]
    ? state.nodesStatus[target].status
    : state.boolsStatus[target]

  if (!isSelected(state, source)) {
    return targetStatus === "missing" ? "missing" : "inactive"
  } else if (!isSelected(state, target)) {
    return "takeable"
  } else {
    return "active"
  }
}

/**
 * Computes the total number of credits of the selected course nodes (excluding hybrids).
 * @param state
 * @return the total credits of the selected courses
 */
export function totalSelectedCredits(state: GraphState): number {
  let total = 0
  Object.values(state.nodesJSON).forEach(nodeJSON => {
    if (!state.hybridsJSON[nodeJSON.id_] && state.nodesStatus[nodeJSON.id_].selected) {
      total += numCredits(nodeJSON.id_)
    }
  })
  return total
}

/**
 * Update the status of the Edge, based on the status of the Node/Bool it points from/to.
 */
export function updateEdgeStatus(
  state: GraphState,
  status: EdgeStatus | undefined,
  edgeID: string,
  source: string,
  target: string
): GraphState {
  if (!status) {
    status = computeEdgeStatus(state, source, target)
  }
  state.edgesStatus[edgeID] = status
  return state
}

/**
 * Update the Bool's state at any moment given the prereqs and current state.
 */
export function updateNodeBool(state: GraphState, boolId: string): GraphState {
  const newState = computeBoolStatus(state, boolId)
  const childs = state.connections.children[boolId]
  const inEdges = state.connections.inEdges[boolId]
  const outEdges = state.connections.outEdges[boolId]

  state.boolsStatus[boolId] = newState

  localStorage.setItem(boolId, newState)
  childs.forEach(node => {
    updateNode(state, node, true)
  })
  const allEdges = outEdges.concat(inEdges)
  allEdges.forEach(edge => {
    const currentEdge = state.edgesJSON[edge]
    updateEdgeStatus(
      state,
      undefined,
      currentEdge.id_,
      currentEdge.source,
      currentEdge.target
    )
  })
  return state
}

/**
 * Update the state/status of a node (and its children/edges).
 * @param recursive whether we should recurse on its children
 */
export function updateNode(
  state: GraphState,
  nodeId: string,
  recursive: boolean
): GraphState {
  const newState = computeNodeStatus(state, nodeId)

  const childs = state.connections.children[nodeId]
  const status = state.nodesStatus[nodeId]?.status || state.boolsStatus[nodeId]

  // Updating the children will be unnecessary if the selected state of the current node has not
  // changed, and the original state was not 'missing'
  const allEdges =
    state.connections.inEdges[nodeId]?.concat(state.connections.outEdges[nodeId]) || []

  if (
    ["active", "overridden"].includes(newState) &&
    ["active", "overridden"].includes(status) &&
    status !== "missing"
  ) {
    localStorage.setItem(nodeId, newState)

    if (nodeId in state.nodesStatus) {
      const nodeStatusEntry = { ...state.nodesStatus[nodeId] }
      nodeStatusEntry.status = newState
      state.nodesStatus[nodeId] = nodeStatusEntry
    } else if (nodeId in state.boolsStatus) {
      state.boolsStatus[nodeId] = newState
    }

    allEdges.forEach(edge => {
      const currentEdge = state.edgesJSON[edge]
      updateEdgeStatus(
        state,
        undefined,
        currentEdge.id_,
        currentEdge.source,
        currentEdge.target
      )
    })
    return state
  }

  if (recursive) {
    if (nodeId in state.nodesStatus) {
      const nodesStatusEntry = { ...state.nodesStatus[nodeId] }
      nodesStatusEntry.status = newState
      state.nodesStatus[nodeId] = nodesStatusEntry
    } else if (nodeId in state.boolsStatus) {
      state.boolsStatus[nodeId] = newState
    }

    localStorage.setItem(nodeId, newState)
    childs?.forEach(n => {
      if (state.nodesStatus[n]) {
        updateNode(state, n, true)
      } else if (state.boolsJSON[n]) {
        updateNodeBool(state, n)
      }
    })
    allEdges.forEach(edge => {
      const currentEdge = state.edgesJSON[edge]
      updateEdgeStatus(
        state,
        undefined,
        currentEdge.id_,
        currentEdge.source,
        currentEdge.target
      )
    })
  } else {
    const nodesStatusEntry = { ...state.nodesStatus[nodeId] }
    nodesStatusEntry.status = newState
    state.nodesStatus[nodeId] = nodesStatusEntry

    allEdges.forEach(edge => {
      const currentEdge = state.edgesJSON[edge]
      updateEdgeStatus(
        state,
        undefined,
        currentEdge.id_,
        currentEdge.source,
        currentEdge.target
      )
    })
    localStorage.setItem(nodeId, newState)
  }
  return state
}

/** Controls the selection and deselection of a node by switching states and updating the graph */
export function toggleSelection(state: GraphState, nodeId: string): GraphState {
  const nodesStatusEntry = { ...state.nodesStatus[nodeId] }
  nodesStatusEntry.selected = !nodesStatusEntry.selected
  state.nodesStatus[nodeId] = nodesStatusEntry
  updateNode(state, nodeId, true)
  return state
}

/**
 * Cross check with the selected focus prerequisites.
 */
export function focusPrereqsBool(state: GraphState, boolId: string): GraphState {
  const status = state.boolsStatus[boolId]
  const inEdges = state.connections.inEdges[boolId]
  const parents = state.connections.parents[boolId]
  // Check if there are any missing prerequisites.
  if (status === "active") {
    return state
  }
  state.boolsStatus[boolId] = "missing"
  inEdges?.forEach(edge => {
    const currentEdge = state.edgesJSON[edge]
    if (!isSelected(state, currentEdge.source)) {
      updateEdgeStatus(
        state,
        "missing",
        currentEdge.id_,
        currentEdge.source,
        currentEdge.target
      )
    }
  })
  parents?.forEach(node => {
    state.nodesStatus[node] ? focusPrereqs(state, node) : focusPrereqsBool(state, node)
  })
  return state
}

/** Sets the status of all missing prerequisites to 'missing' */
export function focusPrereqs(state: GraphState, nodeId: string): GraphState {
  const status = state.nodesStatus[nodeId]?.status
  const inEdges = state.connections.inEdges[nodeId]
  const parents = state.connections.parents[nodeId]
  if (!["inactive", "overridden", "takeable"].includes(status)) {
    return state
  }

  let nodesStatus: Record<string, GraphNodeStatus> = state.nodesStatus
  let nodeStatusEntry = { ...nodesStatus[nodeId] }
  nodeStatusEntry.status = "missing"
  nodesStatus[nodeId] = nodeStatusEntry
  state.nodesStatus = nodesStatus

  state.highlightedNodesDeps.push(nodeId)

  inEdges?.forEach(edge => {
    const currentEdge = state.edgesJSON[edge]
    if (!isSelected(state, currentEdge.source)) {
      updateEdgeStatus(
        state,
        "missing",
        currentEdge.id_,
        currentEdge.source,
        currentEdge.target
      )
    }
  })
  parents?.forEach(node => {
    state.nodesStatus[node] ? focusPrereqs(state, node) : focusPrereqsBool(state, node)
  })
  return state
}

/**
 * Remove the focus preqrequisites if the focus is unselected.
 */
export function unfocusPrereqsBool(state: GraphState, boolId: string): GraphState {
  updateNodeBool(state, boolId)
  const parents = state.connections.parents[boolId]
  parents.forEach(node => {
    state.nodesStatus[node]
      ? unfocusPrereqs(state, node)
      : unfocusPrereqsBool(state, node)
  })
  return state
}

/**
 * Resets 'missing' nodes and edges to the previous statuses:
 *  active, inactive, overridden, takeable
 */
export function unfocusPrereqs(state: GraphState, nodeId: string): GraphState {
  state.highlightedNodesDeps = []
  updateNode(state, nodeId, false)
  const parents = state.connections.parents[nodeId]
  const inEdges = state.connections.inEdges[nodeId]
  parents?.forEach(node => {
    state.nodesStatus[node]
      ? unfocusPrereqs(state, node)
      : unfocusPrereqsBool(state, node)
  })
  inEdges?.forEach(edge => {
    if (state.edgesStatus[edge] === "missing") {
      const currentEdge = state.edgesJSON[edge]
      updateEdgeStatus(
        state,
        undefined,
        currentEdge.id_,
        currentEdge.source,
        currentEdge.target
      )
    }
  })
  return state
}
