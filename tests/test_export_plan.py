"""Офлайн. Запуск python -B -X utf8 -m unittest -v test_export_plan."""
from __future__ import annotations

import copy
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import export_plan as ep
import loadplan as lp

def write(path, data):
    path.write_text(json.dumps(data,ensure_ascii=False),encoding='utf-8-sig')


def sample():
    model = dict(systemLabel=2,version='2024.2.3.0',loadValues=0,sha256='0f'*32,
                 nodes=[[1,0,0,0],[2,2,0,0],[3,4,0,0]],
                 elements=[[1,10,'1,2'],[2,10,'2,3']],
                 cases=[[1,'Собственный вес','',lp.LABELS['P'],''],
                        [2,'Дополнительная','',lp.LABELS['Pt2'],'']],
                 rsn=[dict(name='Итог',factors=[1,-0.5])])
    raw = dict(units='tf',length='m',names={'1':'СОБСТВЕННЫЙ ВЕС','2':'ДОПОЛНИТЕЛЬНАЯ'},
               loads=[dict(target=i,code=16,direction=3,case=1,values=[0.6,0,0,0]) for i in [1,2,2,2,1]],
               rsuRows=[[0,0,0,0,0,0,0,1.1,1,1,1,1,1,1],
                        [2,0,1,5,0,0,0,1.2,0.35,1,0.9,0.7,0.5,1]],
               rsn=copy.deepcopy(model['rsn']),sha256='0F'*32)
    raw['loads'] += [dict(target=2,code=7,direction=3,case=2,values=[-0.1,0.1,0.2,1.5]),
                     dict(target=3,code=0,direction=5,case=2,values=[0.7,0]),
                     dict(target=1,code=6,direction=3,case=2,values=[-0.1,0,0,0])]
    return model,raw


class ExportTests(unittest.TestCase):
    def setUp(self):
        scope = tempfile.TemporaryDirectory()
        self.addCleanup(scope.cleanup)
        self.folder = Path(scope.name)
        self.dest = self.folder/'план.json'

    def save(self,m,r):
        write(self.folder/'model.json',m)
        write(self.folder/'readback.json',r)

    def cli(self,*argv):
        proc = subprocess.run([sys.executable,'-B','-X','utf8',str(ROOT / "scripts" / 'export_plan.py'),*map(str,argv)],
                              capture_output=True, timeout=15, check=False)
        self.assertEqual(proc.stderr,b'')
        return proc.returncode,json.loads(proc.stdout.decode('ascii'))

    def test_cli_multiplicity_and_rsu(self):
        self.save(*sample())
        code,result = self.cli(self.folder,self.dest,'--units','kN')
        self.assertEqual(code,0)
        self.assertTrue(result['hashLinked'] and result['fixedLoads'] and result['verified'])
        self.assertEqual((result['loadCount'],result['groupedLoadCount']),(8,6))
        plan = lp.read(self.dest)
        self.assertEqual(plan['mode'],'replace')
        self.assertEqual(plan['cases'][0]['name'],'Собственный вес')
        self.assertEqual([x['targets'] for x in plan['cases'][0]['loads']],[[1,2],[2,1],[2]])
        self.assertEqual(plan['cases'][0]['loads'][0]['value'],5.88399)
        self.assertEqual(plan['cases'][1]['loads'][0],
            dict(kind='trapezoid',targets=[2],axis='Z',value=-0.980665,
                 system='local',at=0.1,end=1.5,endValue=1.96133))
        self.assertEqual(plan['cases'][1]['loads'][1]['axis'],'MY')
        self.assertEqual(plan['cases'][1]['loads'][2]['system'],'local')
        self.assertEqual(plan['rsu'][1]['kind'],'Pt2')
        self.assertEqual(plan['rsu'][1]['sign'],1)
        self.assertEqual(plan['rsu'][1]['group'],5)
        self.assertEqual(plan['rsn'][0]['factors'],[1,-0.5])
        self.assertEqual(lp.validate(plan)[1],sample()[1]['rsuRows'])

    def test_no_overwrite_cli(self):
        self.save(*sample())
        self.dest.write_bytes(b'old')
        for args in [(),(self.folder,self.dest),(self.folder,self.dest,'--units','kg'),
                     (self.folder,self.dest.with_suffix('.txt'))]:
            code,obj=self.cli(*args)
            self.assertEqual(code,1)
            self.assertEqual(obj['status'],'error')
            self.assertIn('error',obj)
            self.assertEqual(self.dest.read_bytes(),b'old')

    def test_duplicate_json_keys(self):
        self.save(*sample())
        f = self.folder/'readback.json'
        f.write_text('{"units":"kN",'+f.read_text(encoding='utf-8-sig')[1:],encoding='utf-8')
        with self.assertRaisesRegex(ValueError,'Дубликат'):
            ep.export(self.folder,self.dest)
        self.assertFalse(self.dest.exists())

    def test_legacy_and_no_combinations(self):
        model,raw = sample()
        model.pop('loadValues')
        raw.pop('sha256')
        for case in model['cases']:
            case[3]=''
        raw['rsuRows']=[]
        self.save(model,raw)
        result = ep.export(self.folder,self.dest)
        self.assertFalse(result['hashLinked'])
        self.assertIn('loadValues',' '.join(result['warnings']))
        plan = lp.read(self.dest)
        self.assertNotIn('rsu',plan)
        self.assertEqual(plan['rsn'],model['rsn'])
        model['rsn']=raw['rsn']=[]
        self.save(model,raw)
        other = self.folder/'other.json'
        ep.export(self.folder,other)
        self.assertNotIn('rsn',lp.read(other))

    def test_unsupported_or_mismatched_fails_before_write(self):
        for alter in (
            lambda m,r: m.update(loadValues=1),
            lambda m,r: r.update(sha256='F'*64),
            lambda m,r: m.update(version='2023.2'),
            lambda m,r: r.update(units='kN'),
            lambda m,r: r.update(additional=['other']),
            lambda m,r: m.update(systemLabel=4),
            lambda m,r: r.update(rsuRows=[]),
            lambda m,r: r['rsuRows'].pop(),
            lambda m,r: r['rsuRows'][0].__setitem__(4,1),
            lambda m,r: r['rsuRows'][0].__setitem__(3,5),
            lambda m,r: m['cases'][1].__setitem__(3,lp.LABELS['Pl1']),
            lambda m,r: m['cases'][1].__setitem__(3,'Особое'),
            lambda m,r: m['cases'][1].__setitem__(4,'extra'),
            lambda m,r: r['names'].update({'1':'Чужой проект'}),
            lambda m,r: r['rsn'][0].update(factors=[1,0]),
            lambda m,r: m['nodes'].append(m['nodes'][0]),
            lambda m,r: m['elements'].append(m['elements'][0]),
            lambda m,r: m['elements'][0].__setitem__(1,11),
            lambda m,r: m['cases'].append(m['cases'][0]),
            lambda m,r: r['loads'][0].update(code=90),
            lambda m,r: r['loads'][0].update(direction=2),
            lambda m,r: r['loads'][0].update(target=9),
            lambda m,r: r['loads'][0].update(case=5),
            lambda m,r: r['loads'][0].update(values=[0.6,1,0,0]),
            lambda m,r: r['loads'][0].update(values=[0.123456789012345,0,0,0]),
            lambda m,r: r['loads'][5].update(values=[1,1,2,3]),
            lambda m,r: r['loads'][6].update(values=[1,2]),
            lambda m,r: r['loads'][0].update(values=[float('nan'),0,0,0]),
        ):
            with self.subTest(line=alter.__code__.co_firstlineno):
                model,raw=sample()
                alter(model,raw)
                self.save(model,raw)
                with self.assertRaises(ValueError):
                    ep.export(self.folder,self.dest)
                self.assertFalse(self.dest.exists())

    def test_roundtrip_guard(self):
        self.save(*sample())
        def drop_row(plan,geom):
            records,rsu=lp.validate(plan,geom)
            return records[1:],rsu
        with patch.object(ep,'validate',side_effect=drop_row):
            with self.assertRaisesRegex(ValueError,'количество'):
                ep.export(self.folder,self.dest)
        self.assertFalse(self.dest.exists())
