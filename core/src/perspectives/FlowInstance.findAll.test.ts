import { FlowInstance } from './FlowInstance';
import { FlowInstanceRecord } from './FlowModels';
import { SHACLFlow } from '../shacl/SHACLFlow';

const flowOf = (name: string, namespace: string) => {
  const flow = new SHACLFlow(name, namespace);
  flow.addState({ name: 'ready', value: 0 });
  flow.addState({ name: 'done', value: 1 });
  return flow;
};

describe('FlowInstance.findAll reads the flow definitions in one call', () => {
  const todo = flowOf('Todo', 'todo://');
  const review = flowOf('Review', 'review://');
  const record = (id: string, flowUri: string) => ({ id, flowUri, subject: `s://${id}` }) as unknown as FlowInstanceRecord;

  function setup() {
    const perspective: any = {
      flows: jest.fn().mockResolvedValue([
        { name: 'Todo', flow: todo },
        { name: 'Review', flow: review },
      ]),
      getFlow: jest.fn(),
      flowStates: jest.fn().mockResolvedValue([]),
    };
    return perspective;
  }

  afterEach(() => jest.restoreAllMocks());

  it('pairs records of several flows with one flows call', async () => {
    const perspective = setup();
    const find = jest.spyOn(FlowInstanceRecord, 'findAll').mockResolvedValue([
      record('1', todo.flowUri), record('2', review.flowUri), record('3', todo.flowUri),
    ]);

    const found = await FlowInstance.findAll(perspective);

    expect(found.map(f => f.uri)).toEqual(['1', '2', '3']);
    expect(find).toHaveBeenCalledTimes(1);
    expect(perspective.flows).toHaveBeenCalledWith(undefined);
    expect(perspective.flows).toHaveBeenCalledTimes(1);
    expect(perspective.getFlow).not.toHaveBeenCalled();
  });

  it('reads the filter flow and the records through the same single call', async () => {
    const perspective = setup();
    const find = jest.spyOn(FlowInstanceRecord, 'findAll').mockResolvedValue([record('1', todo.flowUri)]);

    const found = await FlowInstance.findAll(perspective, { flowName: 'Todo', subject: 's://1' });

    expect(found.map(f => f.uri)).toEqual(['1']);
    expect(find).toHaveBeenCalledWith(perspective, { where: { flowUri: todo.flowUri, subject: 's://1' } });
    // The name is read as `getFlow` reads it: the unfiltered list also holds flows no name maps.
    expect(perspective.flows).toHaveBeenCalledWith(['Todo']);
    expect(perspective.flows).toHaveBeenCalledTimes(1);
    expect(perspective.getFlow).not.toHaveBeenCalled();
  });

  it('answers [] for an unknown filter flow without reading records', async () => {
    const perspective = setup();
    const find = jest.spyOn(FlowInstanceRecord, 'findAll');

    expect(await FlowInstance.findAll(perspective, 'Missing')).toEqual([]);
    expect(find).not.toHaveBeenCalled();
  });

  it('skips a record whose flow is not defined, and reads no flows when there are no records', async () => {
    const perspective = setup();
    jest.spyOn(FlowInstanceRecord, 'findAll').mockResolvedValue([record('1', 'gone://GoneFlow')]);
    expect(await FlowInstance.findAll(perspective)).toEqual([]);

    const none = setup();
    jest.spyOn(FlowInstanceRecord, 'findAll').mockResolvedValue([]);
    expect(await FlowInstance.findAll(none)).toEqual([]);
    expect(none.flows).not.toHaveBeenCalled();
  });
});
