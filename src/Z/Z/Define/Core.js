let nextDefinitionId = 1;

export const js_getDefinitionId = (definition) => {
  if (!definition.id) {
    definition.id = nextDefinitionId++;
  }
  return definition.id;
};
