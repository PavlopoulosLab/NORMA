import { EDGE_TYPES } from './palette'

// ponytail: mutable page state that several modules assign; ES module bindings are read-only across files
export const S = {
  currentLibView: null,
  // keyed by group name, so no prototype (a group may be called "constructor")
  nodeColorMap: Object.create(null) as Record<string, unknown>,
  groupShapes: Object.create(null) as Record<string, unknown>,
  groupAttrs: Object.create(null) as Record<string, unknown>,
  activeTypes: new Set(Object.keys(EDGE_TYPES)),
  activeGroups: new Set(),
  layoutRunSeq: 0,
  currentNodePalette: 'vivid',
  layoutProgress: null,
  infoNodeId: null,
  autoEdgeIdx: 0,
  historySuspended: 0,
  dataCache: { version: -1, data: null },
  historyGestureOpen: false,
  cyLayoutsRunning: 0,
  // the Cytoscape layouts between their layoutstart and layoutstop; a stopped
  // animated layout can fire layoutstop twice, so this is a set, not a count
  runningCyLayouts: new Set<unknown>(),
  frRequestSeq: 0,
  normaEntrySeq: 0,
  viewSeq: 0,
  activeViewId: null,
  DEFAULT_VIEW_CONFIG: null,
}
