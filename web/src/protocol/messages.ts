import { Ajv } from 'ajv';
import schema from '../../../protocol/schema.json';
import type { Protocol } from './types.gen';

export type * from './types.gen';

/** Every message in the protocol, by its name in the schema. */
export type MessageName = keyof Protocol;

/** What each method takes, and what it answers with (one, or a stream of them). */
export interface Methods {
  'project.list': { params: Protocol['ProjectListParams']; result: 'ProjectListResult' };
  'project.watch': { params: Protocol['NoParams']; result: 'WatchEvent' };
  'project.sources': { params: Protocol['NoParams']; result: 'ProjectSourcesResult' };
  'project.clean': { params: Protocol['NoParams']; result: 'EmptyResult' };
  'project.render': { params: Protocol['NoParams']; result: 'RenderEvent' };
  'server.status': { params: Protocol['NoParams']; result: 'ServerStatusResult' };
  'server.restart': { params: Protocol['NoParams']; result: 'EmptyResult' };
  'file.read': { params: Protocol['FileReadParams']; result: 'FileReadResult' };
  'file.write': { params: Protocol['FileWriteParams']; result: 'FileWriteResult' };
  'directory.create': { params: Protocol['DirectoryCreateParams']; result: 'EmptyResult' };
  'entry.move': { params: Protocol['EntryMoveParams']; result: 'EmptyResult' };
  'entry.delete': { params: Protocol['EntryDeleteParams']; result: 'EmptyResult' };
  'document.build': { params: Protocol['DocumentBuildParams']; result: 'BuildEvent' };
  'document.preview': { params: Protocol['DocumentPreviewParams']; result: 'DocumentPreviewResult' };
}

/** The server and this client disagree about the protocol: a bug, not a user error. */
export class ProtocolError extends Error {
  override name = 'ProtocolError';
}

const ajv = new Ajv();
ajv.addSchema(schema);

/** Checks data from the server against the schema, so its type can be trusted. */
export function parseMessage<N extends MessageName>(name: N, data: unknown): Protocol[N] {
  const validate = ajv.getSchema(`${schema.$id}#/definitions/${name}`); // compiled once
  if (!validate?.(data)) {
    throw new ProtocolError(`Unexpected ${name} from the server: ${ajv.errorsText(validate?.errors)}`);
  }
  return data as Protocol[N];
}
