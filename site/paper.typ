#import "../lib.typ": nonsense

#nonsense(
  seed: int(sys.inputs.at("seed", default: "1")),
  length: int(sys.inputs.at("length", default: "30")),
)
