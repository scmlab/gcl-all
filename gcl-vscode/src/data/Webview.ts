export type WebviewMessage = ReduceMessage | ProofMessage;

export type ReduceTarget =
  | { tag: "ProofObligation"; contents: number }
  | { tag: "SpecificationPrecondition"; contents: number }
  | { tag: "SpecificationPostcondition"; contents: number };

// Every message names the file of the page it was sent from.
type ReduceMessage = {
  action: "reduce";
  filePath: string;
  redex: number[];
} & ({ po: number } | { target: ReduceTarget });

type ProofMessage = {
  action: "proof";
  filePath: string;
  pred: string;
};
